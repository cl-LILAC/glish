;;;; history.lisp — Shared append-only S-expression command history for glish

(in-package #:glish.history)

(defvar *active-history* nil
  "Active HISTORY-STORE for the current interactive glish session.")

(defstruct history-entry
  (ts  0  :type integer)
  (cwd "" :type string)
  (rc  0  :type integer)
  (cmd "" :type string))

(defstruct history-store
  (file-path   nil)
  (entries     (make-array 64 :adjustable t :fill-pointer 0))
  (max-entries 10000 :type integer)
  (revision    0     :type fixnum))

(defun unix-timestamp-now ()
  (- (get-universal-time) 2208988800))

(defun default-history-path ()
  "Resolve the history file path from GLISH_HISTORY_FILE, XDG_DATA_HOME, or HOME."
  (let ((explicit (glish.posix:shell-getenv "GLISH_HISTORY_FILE")))
    (when (and explicit (> (length explicit) 0))
      (return-from default-history-path explicit)))
  (let ((xdg (glish.posix:shell-getenv "XDG_DATA_HOME"))
        (home (or (glish.posix:shell-getenv "HOME") "/tmp")))
    (if (and xdg (> (length xdg) 0))
        (concatenate 'string (string-right-trim "/" xdg) "/glish/history.sexp")
        (concatenate 'string (string-right-trim "/" home) "/.local/share/glish/history.sexp"))))

(defun parse-history-line (line)
  "Safely parse one S-expression history line with *READ-EVAL* NIL."
  (handler-case
      (let ((*read-eval* nil)
            (*package* (find-package '#:keyword)))
        (let ((form (read-from-string line nil nil)))
          (when (and (listp form) (stringp (getf form :cmd)))
            (make-history-entry
             :ts  (if (integerp (getf form :ts)) (getf form :ts) 0)
             :cwd (if (stringp (getf form :cwd)) (getf form :cwd) "")
             :rc  (if (integerp (getf form :rc)) (getf form :rc) 0)
             :cmd (getf form :cmd)))))
    (error () nil)))

(defun load-history (&optional (path (default-history-path)))
  "Load history entries from PATH into a fresh HISTORY-STORE."
  (let ((store (make-history-store :file-path path)))
    (when (and path (probe-file path))
      (handler-case
          (with-open-file (in path :direction :input :external-format :utf-8)
            (loop for line = (read-line in nil nil)
                  while line
                  do (let ((entry (parse-history-line line)))
                       (when entry
                         (vector-push-extend entry (history-store-entries store))))))
        (error () nil)))
    ;; Trim to max-entries keeping most recent
    (let* ((vec (history-store-entries store))
           (len (length vec))
           (cap (history-store-max-entries store)))
      (when (> len cap)
        (let ((trimmed (make-array cap :adjustable t :fill-pointer 0)))
          (loop for i from (- len cap) below len
                do (vector-push-extend (aref vec i) trimmed))
          (setf (history-store-entries store) trimmed))))
    store))

(defun history-entries (store)
  (history-store-entries store))

(defun history-file-path (store)
  (history-store-file-path store))

(defun append-history (store cmd &key (cwd "") (rc 0))
  "Append CMD to STORE in memory and on disk (skips blank, leading-space, or consecutive dup)."
  (when (or (null store) (null cmd))
    (return-from append-history nil))
  (let ((trimmed (string-trim '(#\Space #\Tab #\Newline #\Return) cmd)))
    (when (or (zerop (length trimmed))
              ;; Leading space keeps private commands out of history
              (char= (char cmd 0) #\Space))
      (return-from append-history nil))
    (let* ((vec (history-store-entries store))
           (len (length vec)))
      (when (and (> len 0)
                 (string= (history-entry-cmd (aref vec (1- len))) trimmed))
        (return-from append-history nil))
      (let ((entry (make-history-entry :ts (unix-timestamp-now)
                                       :cwd (or cwd "")
                                       :rc (or rc 0)
                                       :cmd trimmed))
            (cap (history-store-max-entries store)))
        (when (> cap 0)
          (if (< len cap)
              (vector-push-extend entry vec)
              (let ((drop (1+ (- len cap))))
                (replace vec vec :start1 0 :start2 drop :end2 len)
                (loop for i from (1- cap) below len
                      do (setf (aref vec i) nil))
                (setf (fill-pointer vec) (1- cap))
                (vector-push-extend entry vec))))
        (incf (history-store-revision store))
        (let ((path (history-store-file-path store)))
          (when path
            (handler-case
                (progn
                  (ensure-directories-exist path)
                  (with-open-file (out path :direction :output
                                            :if-exists :append
                                            :if-does-not-exist :create
                                            :external-format :utf-8)
                    (let ((*print-readably* nil)
                          (*print-pretty* nil))
                      (format out "(:ts ~D :cwd ~S :rc ~D :cmd ~S)~%"
                              (history-entry-ts entry)
                              (history-entry-cwd entry)
                              (history-entry-rc entry)
                              (history-entry-cmd entry)))))
              (error () nil))))
        entry))))

(defun search-history-prefix (store prefix &key from-index)
  "Search backward from FROM-INDEX (default end) for an entry whose cmd starts with PREFIX.
Returns (values entry index) or (values nil nil)."
  (when (null store)
    (return-from search-history-prefix (values nil nil)))
  (let* ((vec (history-store-entries store))
         (plen (length prefix))
         (start (if from-index
                    (min (1- from-index) (1- (length vec)))
                    (1- (length vec)))))
    (loop for i from start downto 0
          for entry = (aref vec i)
          for cmd = (history-entry-cmd entry)
          when (and (>= (length cmd) plen)
                    (string= cmd prefix :end1 plen))
            return (values entry i)
          finally (return (values nil nil)))))

(defun search-history-substring (store query &key (skip 0))
  "Search backward for the (SKIP+1)-th unique command containing QUERY (case-insensitive).
Returns (values entry index) or (values nil nil)."
  (when (or (null store) (null query))
    (return-from search-history-substring (values nil nil)))
  (let* ((vec (history-store-entries store))
         (empty-q (zerop (length query)))
         (seen-ht (when (> skip 8) (make-hash-table :test #'equal :size (+ skip 8))))
         (seen-list nil)
         (hits 0))
    (loop for i from (1- (length vec)) downto 0
          for entry = (aref vec i)
          for cmd = (history-entry-cmd entry)
          when (or empty-q (search query cmd :test #'char-equal))
            do (let ((dup-p (cond
                              ((zerop skip) nil)
                              (seen-ht (gethash cmd seen-ht))
                              (t (member cmd seen-list :test #'string=)))))
                 (unless dup-p
                   (if (= hits skip)
                       (return (values entry i))
                       (progn
                         (if seen-ht
                             (setf (gethash cmd seen-ht) t)
                             (push cmd seen-list))
                         (incf hits)))))
          finally (return (values nil nil)))))

(defun recent-history (store &optional (count 50))
  "Return up to COUNT most recent entries in chronological order."
  (when (null store)
    (return-from recent-history nil))
  (let* ((vec (history-store-entries store))
         (len (length vec))
         (start (max 0 (- len count))))
    (loop for i from start below len
          collect (aref vec i))))
