;;;; data.lisp — Pretty TTY tables (Generix CADR Mono box-drawing), CLOS ps/ls*, JSON, and collection helpers

(in-package #:glish.data)

(defvar *pretty-tables-p* t
  "When T and outputting to an interactive TTY, render lists of CLOS objects/plists/alists as ANSI tables.")

;;; CLOS Structured OS Objects

(defclass os-process ()
  ((pid     :initarg :pid     :initform 0  :reader proc-pid)
   (name    :initarg :name    :initform "" :reader proc-name)
   (state   :initarg :state   :initform "" :reader proc-state)
   (rss-mb  :initarg :rss-mb  :initform 0  :reader proc-rss-mb)
   (cmdline :initarg :cmdline :initform "" :reader proc-cmdline)))

(defmethod print-object ((p os-process) stream)
  (print-unreadable-object (p stream :type t)
    (format stream "~D ~A (~D MB)" (proc-pid p) (proc-name p) (proc-rss-mb p))))

(defclass file-entry ()
  ((name  :initarg :name  :initform ""    :reader file-name)
   (kind  :initarg :kind  :initform :file :reader file-kind)
   (size  :initarg :size  :initform 0     :reader file-size)
   (mode  :initarg :mode  :initform 0     :reader file-mode)
   (mtime :initarg :mtime :initform 0     :reader file-mtime)))

(defmethod print-object ((f file-entry) stream)
  (print-unreadable-object (f stream :type t)
    (format stream "~A (~A ~D B)" (file-name f) (file-kind f) (file-size f))))

;;; Generic Table Introspection Protocol

(defgeneric object-columns (object)
  (:documentation "Return an alist of (COLUMN-HEADER-STRING . VALUE) pairs for OBJECT, or NIL."))

(defmethod object-columns ((p os-process))
  (list (cons "PID" (proc-pid p))
        (cons "NAME" (proc-name p))
        (cons "STATE" (proc-state p))
        (cons "RSS_MB" (proc-rss-mb p))
        (cons "CMDLINE" (proc-cmdline p))))

(defmethod object-columns ((f file-entry))
  (list (cons "NAME" (file-name f))
        (cons "KIND" (string-downcase (symbol-name (file-kind f))))
        (cons "SIZE" (file-size f))
        (cons "MODE" (format nil "~4,'0O" (logand (file-mode f) #o7777)))))

(defun plist-p (x)
  (and (listp x)
       (consp x)
       (evenp (length x))
       (loop for rest on x by #'cddr
             always (keywordp (first rest)))))

(defun alist-of-records-p (x)
  (and (listp x)
       (consp x)
       (every (lambda (pair)
                (and (consp pair)
                     (or (stringp (car pair)) (symbolp (car pair)))
                     (not (consp (car pair)))))
              x)))

(defmethod object-columns ((obj list))
  (cond
    ((plist-p obj)
     (loop for (k v) on obj by #'cddr
           collect (cons (symbol-name k) v)))
    ((alist-of-records-p obj)
     (loop for (k . v) in obj
           collect (cons (if (stringp k) k (symbol-name k)) v)))
    (t nil)))

(defmethod object-columns ((obj hash-table))
  (let ((pairs nil))
    (maphash (lambda (k v)
               (push (cons (if (stringp k) k (princ-to-string k)) v) pairs))
             obj)
    (sort pairs #'string< :key #'car)))

(defmethod object-columns ((obj standard-object))
  (let ((slots (sb-mop:class-slots (class-of obj)))
        (pairs nil))
    (dolist (s slots)
      (let ((sname (sb-mop:slot-definition-name s)))
        (when (slot-boundp obj sname)
          (push (cons (symbol-name sname) (slot-value obj sname)) pairs))))
    (nreverse pairs)))

(defmethod object-columns ((obj t))
  nil)

(defun tabular-object-p (obj)
  "Return T when OBJ is a non-empty list of structured rows suitable for table rendering."
  (and (listp obj)
       (consp obj)
       (let ((first-cols (object-columns (first obj))))
         (and first-cols
              ;; Avoid turning plain keyword plists like (:a 1 :b 2) into a multi-row list
              (not (keywordp (first obj)))
              (every (lambda (row) (not (null (object-columns row)))) obj)))))

(defun truncate-cell (str max-w)
  (if (<= (length str) max-w)
      str
      (if (<= max-w 1)
          (subseq str 0 max-w)
          (concatenate 'string (subseq str 0 (1- max-w)) "…"))))

(defun cell->string (val)
  (cond
    ((null val) "")
    ((stringp val) val)
    ((pathnamep val) (namestring val))
    ((keywordp val) (string-downcase (symbol-name val)))
    (t (princ-to-string val))))

(defun format-table (rows &key (stream *standard-output*) (ansi-p t) (max-col-width 48))
  "Render ROWS (list of CLOS objects, plists, alists, or hash-tables) as a crisp Unicode box table."
  (when (null rows)
    (return-from format-table (values)))
  (let* ((esc (code-char 27))
         (row-alists (mapcar #'object-columns rows))
         (headers nil)
         (seen-h (make-hash-table :test #'equal)))
    ;; Preserve column order across rows
    (dolist (al row-alists)
      (dolist (pair al)
        (unless (gethash (car pair) seen-h)
          (setf (gethash (car pair) seen-h) t)
          (push (car pair) headers))))
    (setf headers (nreverse headers))
    (let* ((ncols (length headers))
           (widths (make-array ncols :initial-element 0))
           (numeric-col (make-array ncols :initial-element t))
           (cells nil))
      (loop for h in headers
            for ci from 0
            do (setf (aref widths ci) (min max-col-width (length h))))
      (dolist (al row-alists)
        (let ((rvec (make-array ncols :initial-element "")))
          (loop for h in headers
                for ci from 0
                do (let* ((pair (assoc h al :test #'string=))
                          (raw (cdr pair))
                          (s (truncate-cell (cell->string raw) max-col-width)))
                     (unless (or (null raw) (numberp raw))
                       (setf (aref numeric-col ci) nil))
                     (setf (aref rvec ci) s)
                     (setf (aref widths ci) (max (aref widths ci) (length s)))))
          (push rvec cells)))
      (setf cells (nreverse cells))
      (flet ((draw-rule (left mid right)
               (when ansi-p (format stream "~C[90m" esc))
               (write-char left stream)
               (loop for ci from 0 below ncols
                     do (when (> ci 0) (write-char mid stream))
                        (dotimes (k (+ (aref widths ci) 2))
                          (write-char #\─ stream)))
               (write-char right stream)
               (when ansi-p (format stream "~C[0m" esc))
               (terpri stream)))
        (draw-rule #\┌ #\┬ #\┐)
        ;; Header row
        (when ansi-p (format stream "~C[90m│~C[0m" esc esc))
        (unless ansi-p (write-char #\│ stream))
        (loop for h in headers
              for ci from 0
              do (let ((w (aref widths ci)))
                   (when ansi-p (format stream "~C[1;36m" esc))
                   (format stream " ~VA " w (truncate-cell h w))
                   (when ansi-p (format stream "~C[0m~C[90m│~C[0m" esc esc esc))
                   (unless ansi-p (write-char #\│ stream))))
        (terpri stream)
        (draw-rule #\├ #\┼ #\┤)
        ;; Data rows
        (dolist (rvec cells)
          (when ansi-p (format stream "~C[90m│~C[0m" esc esc))
          (unless ansi-p (write-char #\│ stream))
          (loop for ci from 0 below ncols
                do (let ((w (aref widths ci))
                         (val (aref rvec ci)))
                     (if (aref numeric-col ci)
                         (format stream " ~V@A " w val)
                         (format stream " ~VA " w val))
                     (when ansi-p (format stream "~C[90m│~C[0m" esc esc))
                     (unless ansi-p (write-char #\│ stream))))
          (terpri stream))
        (draw-rule #\└ #\┴ #\┘)))))

;;; Structured OS Helpers: ps, ls*

(defun read-small-file (path)
  (handler-case
      (with-open-file (in path :direction :input :external-format :utf-8)
        (let ((buf (make-string 4096)))
          (subseq buf 0 (read-sequence buf in))))
    (error () nil)))

(defun parse-proc-entry (pid-str)
  (let* ((stat-txt (read-small-file (format nil "/proc/~A/stat" pid-str)))
         (lp (and stat-txt (position #\( stat-txt)))
         (rp (and stat-txt (position #\) stat-txt :from-end t))))
    (when (and lp rp (> rp lp))
      (let* ((pid (parse-integer pid-str))
             (name (subseq stat-txt (1+ lp) rp))
             (rest-str (string-trim '(#\Space #\Tab #\Newline) (subseq stat-txt (1+ rp))))
             (fields nil)
             (start 0)
             (len (length rest-str)))
        (loop for i from 0 below len
              when (char= (char rest-str i) #\Space)
                do (when (> i start) (push (subseq rest-str start i) fields))
                   (setf start (1+ i)))
        (when (< start len) (push (subseq rest-str start) fields))
        (setf fields (nreverse fields))
        ;; fields[0] = state, fields[21] = rss in pages (field 24 of /proc/pid/stat minus 3)
        (let* ((state (or (nth 0 fields) "?"))
               (rss-pages (or (ignore-errors (parse-integer (or (nth 21 fields) "0"))) 0))
               (rss-mb (round (/ (* rss-pages 4096.0) (* 1024.0 1024.0))))
               (raw-cmd (or (read-small-file (format nil "/proc/~A/cmdline" pid-str)) ""))
               (cmdline (string-trim '(#\Space)
                                     (substitute #\Space #\Nul raw-cmd))))
          (make-instance 'os-process
                         :pid pid
                         :name name
                         :state state
                         :rss-mb rss-mb
                         :cmdline (if (> (length cmdline) 0) cmdline (format nil "[~A]" name))))))))

(defun ps ()
  "Return a list of OS-PROCESS CLOS objects read from /proc."
  (let ((procs nil)
        (dir nil))
    (handler-case
        (unwind-protect
             (progn
               (setf dir (sb-posix:opendir "/proc"))
               (loop for dirent = (sb-posix:readdir dir)
                     until (sb-alien:null-alien dirent)
                     do (let ((name (sb-posix:dirent-name dirent)))
                          (when (and (> (length name) 0) (every #'digit-char-p name))
                            (let ((p (parse-proc-entry name)))
                              (when p (push p procs)))))))
          (when dir (sb-posix:closedir dir)))
      (error () nil))
    (sort procs #'< :key #'proc-pid)))

(defun ls* (&optional (dir-path nil) all-p)
  "Return a list of FILE-ENTRY CLOS objects for DIR-PATH (defaults to current shell CWD)."
  (let* ((cwd (or dir-path
                  (and glish.env:*shell* (glish.env:shell-cwd glish.env:*shell*))
                  (glish.posix:shell-getcwd)))
         (entries nil)
         (dir nil))
    (handler-case
        (unwind-protect
             (progn
               (setf dir (sb-posix:opendir cwd))
               (loop for dirent = (sb-posix:readdir dir)
                     until (sb-alien:null-alien dirent)
                     do (let ((name (sb-posix:dirent-name dirent)))
                          (when (and (string/= name ".")
                                     (string/= name "..")
                                     (or all-p (char/= (char name 0) #\.)))
                            (let* ((full (if (string= cwd "/")
                                             (concatenate 'string "/" name)
                                             (concatenate 'string (string-right-trim "/" cwd) "/" name)))
                                   (st (handler-case (sb-posix:lstat full) (error () nil))))
                              (when st
                                (let* ((m (sb-posix:stat-mode st))
                                       (kind (cond
                                               ((sb-posix:s-isdir m) :dir)
                                               ((sb-posix:s-islnk m) :link)
                                               ((sb-posix:s-isreg m) :file)
                                               (t :other))))
                                  (push (make-instance 'file-entry
                                                       :name name
                                                       :kind kind
                                                       :size (sb-posix:stat-size st)
                                                       :mode m
                                                       :mtime (sb-posix:stat-mtime st))
                                        entries))))))))
          (when dir (sb-posix:closedir dir)))
      (error () nil))
    (sort entries #'string< :key #'file-name)))

;;; Pure-CL RFC 8259 JSON Parser & Serializer (zero external deps!)

(defun from-json (&optional (input nil input-supplied-p))
  "Parse JSON string or stream (defaults to *PIPE-INPUT*) into Lisp values.
JSON objects -> alists of (key-string . value), arrays -> lists, true/false -> t/nil, null -> nil."
  (let* ((src (cond
                (input-supplied-p
                 (if (streamp input)
                     (with-output-to-string (out)
                       (let ((buf (make-string 4096)))
                         (loop for n = (read-sequence buf input) while (> n 0)
                               do (write-string buf out :end n))))
                     (princ-to-string input)))
                (t
                 (let ((pi-val (symbol-value (find-symbol "*PIPE-INPUT*" '#:glish.eval))))
                   (cond
                     ((streamp pi-val)
                      (with-output-to-string (out)
                        (let ((buf (make-string 4096)))
                          (loop for n = (read-sequence buf pi-val) while (> n 0)
                                do (write-string buf out :end n)))))
                     ((stringp pi-val) pi-val)
                     (t ""))))))
         (len (length src))
         (pos 0))
    (labels ((skip-ws ()
               (loop while (and (< pos len)
                                (member (char src pos) '(#\Space #\Tab #\Newline #\Return)))
                     do (incf pos)))
             (peek () (when (< pos len) (char src pos)))
             (adv () (prog1 (char src pos) (incf pos)))
             (parse-str ()
               (adv) ; "
               (with-output-to-string (out)
                 (loop
                   (when (>= pos len) (error "Unterminated JSON string"))
                   (let ((c (adv)))
                     (cond
                       ((char= c #\") (return))
                       ((char= c #\\)
                        (when (>= pos len) (error "Unterminated JSON escape"))
                        (let ((e (adv)))
                          (case e
                            (#\" (write-char #\" out))
                            (#\\ (write-char #\\ out))
                            (#\/ (write-char #\/ out))
                            (#\b (write-char #\Backspace out))
                            (#\f (write-char #\Page out))
                            (#\n (write-char #\Newline out))
                            (#\r (write-char #\Return out))
                            (#\t (write-char #\Tab out))
                            (#\u
                             (when (> (+ pos 4) len) (error "Truncated \\u escape in JSON"))
                             (let ((code (parse-integer src :start pos :end (+ pos 4) :radix 16)))
                               (incf pos 4)
                               (write-char (code-char code) out)))
                            (otherwise (write-char e out)))))
                       (t (write-char c out)))))))
             (parse-num ()
               (let ((st pos))
                 (when (eql (peek) #\-) (adv))
                 (loop while (and (peek) (digit-char-p (peek))) do (adv))
                 (let ((float-p nil))
                   (when (eql (peek) #\.)
                     (setf float-p t)
                     (adv)
                     (loop while (and (peek) (digit-char-p (peek))) do (adv)))
                   (when (member (peek) '(#\e #\E))
                     (setf float-p t)
                     (adv)
                     (when (member (peek) '(#\+ #\-)) (adv))
                     (loop while (and (peek) (digit-char-p (peek))) do (adv)))
                   (let ((tok (subseq src st pos)))
                     (if float-p
                         (let ((*read-default-float-format* 'double-float))
                           (read-from-string tok))
                         (parse-integer tok))))))
             (parse-array ()
               (adv) ; [
               (skip-ws)
               (when (eql (peek) #\]) (adv) (return-from parse-array nil))
               (let ((items nil))
                 (loop
                   (push (parse-val) items)
                   (skip-ws)
                   (cond
                     ((eql (peek) #\,) (adv))
                     ((eql (peek) #\]) (adv) (return (nreverse items)))
                     (t (error "Expected ',' or ']' in JSON array at ~D" pos))))))
             (parse-obj ()
               (adv) ; {
               (skip-ws)
               (when (eql (peek) #\}) (adv) (return-from parse-obj nil))
               (let ((pairs nil))
                 (loop
                   (skip-ws)
                   (unless (eql (peek) #\") (error "Expected JSON object key string at ~D" pos))
                   (let ((k (parse-str)))
                     (skip-ws)
                     (unless (eql (adv) #\:) (error "Expected ':' after JSON key at ~D" pos))
                     (let ((v (parse-val)))
                       (push (cons k v) pairs)))
                   (skip-ws)
                   (cond
                     ((eql (peek) #\,) (adv))
                     ((eql (peek) #\}) (adv) (return (nreverse pairs)))
                     (t (error "Expected ',' or '}' in JSON object at ~D" pos))))))
             (parse-val ()
               (skip-ws)
               (let ((c (peek)))
                 (cond
                   ((null c) (error "Unexpected end of JSON input"))
                   ((char= c #\") (parse-str))
                   ((char= c #\[) (parse-array))
                   ((char= c #\{) (parse-obj))
                   ((or (char= c #\-) (digit-char-p c)) (parse-num))
                   ((and (<= (+ pos 4) len) (string= src "true" :start1 pos :end1 (+ pos 4)))
                    (incf pos 4) t)
                   ((and (<= (+ pos 5) len) (string= src "false" :start1 pos :end1 (+ pos 5)))
                    (incf pos 5) nil)
                   ((and (<= (+ pos 4) len) (string= src "null" :start1 pos :end1 (+ pos 4)))
                    (incf pos 4) nil)
                   (t (error "Unexpected JSON token '~C' at ~D" c pos))))))
      (skip-ws)
      (when (>= pos len) (return-from from-json nil))
      (parse-val))))

(defun write-json-string (s out)
  (write-char #\" out)
  (loop for c across s
        do (case c
             (#\" (write-string "\\\"" out))
             (#\\ (write-string "\\\\" out))
             (#\Newline (write-string "\\n" out))
             (#\Return (write-string "\\r" out))
             (#\Tab (write-string "\\t" out))
             (otherwise (write-char c out))))
  (write-char #\" out))

(defun to-json (&optional (value nil value-supplied-p))
  "Serialize VALUE (defaults to *PIPE-INPUT*) to a JSON string."
  (let ((obj (if value-supplied-p
                 value
                 (symbol-value (find-symbol "*PIPE-INPUT*" '#:glish.eval)))))
    (with-output-to-string (out)
      (labels ((emit (x)
                 (cond
                   ((null x) (write-string "null" out))
                   ((eq x t) (write-string "true" out))
                   ((stringp x) (write-json-string x out))
                   ((integerp x) (format out "~D" x))
                   ((realp x) (format out "~F" (float x 1.0d0)))
                   ((pathnamep x) (write-json-string (namestring x) out))
                   ((symbolp x) (write-json-string (string-downcase (symbol-name x)) out))
                   ((or (plist-p x) (alist-of-records-p x) (hash-table-p x) (typep x 'standard-object))
                    (let ((cols (object-columns x)))
                      (write-char #\{ out)
                      (loop for (k . v) in cols
                            for idx from 0
                            do (when (> idx 0) (write-char #\, out))
                               (write-json-string k out)
                               (write-char #\: out)
                               (emit v))
                      (write-char #\} out)))
                   ((listp x)
                    (write-char #\[ out)
                    (loop for item in x
                          for idx from 0
                          do (when (> idx 0) (write-char #\, out))
                             (emit item))
                    (write-char #\] out))
                   ((vectorp x)
                    (write-char #\[ out)
                    (loop for item across x
                          for idx from 0
                          do (when (> idx 0) (write-char #\, out))
                             (emit item))
                    (write-char #\] out))
                   (t (write-json-string (princ-to-string x) out)))))
        (emit obj)))))

;;; Functional Collection Helpers (for hybrid Lisp pipelines)

(defun pipe-seq-or-default (seq seq-supplied-p)
  (let ((v (if seq-supplied-p
               seq
               (symbol-value (find-symbol "*PIPE-INPUT*" '#:glish.eval)))))
    (cond
      ((null v) nil)
      ((streamp v)
       (loop for line = (read-line v nil nil) while line collect line))
      ((listp v) v)
      ((vectorp v) (coerce v 'list))
      (t (list v)))))

(defun sort-by (key-fn &key (seq nil seq-supplied-p) desc)
  "Sort SEQ (defaults to *PIPE-INPUT*) by KEY-FN (numbers or strings), ascending or :DESC T."
  (let ((copy (copy-list (pipe-seq-or-default seq seq-supplied-p))))
    (sort copy
          (lambda (a b)
            (let ((ka (funcall key-fn a))
                  (kb (funcall key-fn b)))
              (cond
                ((and (numberp ka) (numberp kb))
                 (if desc (> ka kb) (< ka kb)))
                (t
                 (let ((sa (cell->string ka))
                       (sb (cell->string kb)))
                   (if desc (string> sa sb) (string< sa sb))))))))))

(defun group-by (key-fn &optional (seq nil seq-supplied-p))
  "Group SEQ (defaults to *PIPE-INPUT*) by KEY-FN into an alist of (key . items-list)."
  (let ((ht (make-hash-table :test #'equal))
        (order nil))
    (dolist (item (pipe-seq-or-default seq seq-supplied-p))
      (let ((k (funcall key-fn item)))
        (unless (nth-value 1 (gethash k ht))
          (push k order))
        (push item (gethash k ht))))
    (loop for k in (nreverse order)
          collect (cons k (nreverse (gethash k ht))))))

(defun take (n &optional (seq nil seq-supplied-p))
  "Return the first N items of SEQ (defaults to *PIPE-INPUT*)."
  (let ((items (pipe-seq-or-default seq seq-supplied-p)))
    (subseq items 0 (min (max 0 n) (length items)))))
