;;;; complete.lisp — Context-aware tab completion (Lisp symbols, commands, $vars, paths)

(in-package #:glish.complete)

(defconstant +lambda-char+ (code-char #x03BB))

(defstruct (completion-result (:conc-name completion-))
  (start         0     :type fixnum)
  (end           0     :type fixnum)
  (candidates    nil   :type list)
  (common-prefix ""    :type string)
  (kind          :path :type keyword)) ; :lisp, :command, :var, :path

(defun compute-common-prefix (strings)
  (cond
    ((null strings) "")
    ((null (rest strings)) (first strings))
    (t
     (let* ((first-s (first strings))
            (limit (length first-s)))
       (dolist (s (rest strings))
         (let ((k (or (mismatch first-s s :end1 limit) (min limit (length s)))))
           (setf limit (min limit k))))
       (subseq first-s 0 limit)))))

;;; Context detection

(defun inside-quasiquote-lisp-p (text cursor)
  "Return T if CURSOR lies inside an unclosed ,(...), λ(...), ,@(...), or λ@(...) form."
  (let ((i 0)
        (limit (min cursor (length text)))
        (in-sq nil)
        (in-dq nil)
        (lisp-depth 0))
    (loop while (< i limit)
          do (let ((c (char text i)))
               (cond
                 ((> lisp-depth 0)
                  (cond
                    ((char= c #\\) (incf i 2))
                    ((char= c #\")
                     (incf i)
                     (loop while (< i limit)
                           do (let ((sc (char text i)))
                                (incf i)
                                (cond
                                  ((char= sc #\\) (when (< i limit) (incf i)))
                                  ((char= sc #\") (return))))))
                    ((char= c #\() (incf lisp-depth) (incf i))
                    ((char= c #\)) (decf lisp-depth) (incf i))
                    (t (incf i))))
                 (in-sq
                  (when (char= c #\') (setf in-sq nil))
                  (incf i))
                 (in-dq
                  (cond
                    ((char= c #\\) (incf i 2))
                    ((char= c #\") (setf in-dq nil) (incf i))
                    ((and (or (char= c #\,) (char= c +lambda-char+))
                          (< (1+ i) limit)
                          (char= (char text (1+ i)) #\())
                     (setf lisp-depth 1) (incf i 2))
                    ((and (or (char= c #\,) (char= c +lambda-char+))
                          (< (+ i 2) limit)
                          (char= (char text (1+ i)) #\@)
                          (char= (char text (+ i 2)) #\())
                     (setf lisp-depth 1) (incf i 3))
                    (t (incf i))))
                 (t
                  (cond
                    ((char= c #\\) (incf i 2))
                    ((char= c #\') (setf in-sq t) (incf i))
                    ((char= c #\") (setf in-dq t) (incf i))
                    ((and (or (char= c #\,) (char= c +lambda-char+))
                          (< (1+ i) limit)
                          (char= (char text (1+ i)) #\())
                     (setf lisp-depth 1) (incf i 2))
                    ((and (or (char= c #\,) (char= c +lambda-char+))
                          (< (+ i 2) limit)
                          (char= (char text (1+ i)) #\@)
                          (char= (char text (+ i 2)) #\())
                     (setf lisp-depth 1) (incf i 3))
                    (t (incf i)))))))
    (> lisp-depth 0)))

(defun lisp-sym-char-p (c)
  (and (not (member c '(#\Space #\Tab #\Newline #\Return #\( #\) #\" #\' #\` #\, #\;)))
       (char/= c +lambda-char+)))

(defun complete-lisp-symbol (text cursor)
  "Complete a Common Lisp symbol or package-qualified symbol ending at CURSOR."
  (let ((start cursor))
    (loop while (and (> start 0) (lisp-sym-char-p (char text (1- start))))
          do (decf start))
    (let* ((token (subseq text start cursor))
           (colon (position #\: token))
           (cands nil))
      (cond
        ;; Package-qualified completion: pkg:sym or pkg::sym
        (colon
         (let* ((double-p (and (< (1+ colon) (length token))
                               (char= (char token (1+ colon)) #\:)))
                (pkg-name (string-upcase (subseq token 0 colon)))
                (sym-prefix (string-upcase (subseq token (+ colon (if double-p 2 1)))))
                (pkg (if (zerop (length pkg-name))
                         (find-package '#:keyword)
                         (find-package pkg-name)))
                (qual-prefix (subseq token 0 (+ colon (if double-p 2 1)))))
           (when pkg
             (flet ((consider (sym)
                      (let ((name (symbol-name sym)))
                        (when (and (>= (length name) (length sym-prefix))
                                   (string= name sym-prefix :end1 (length sym-prefix)))
                          (push (concatenate 'string qual-prefix (string-downcase name)) cands)))))
               (if double-p
                   (do-symbols (s pkg)
                     (when (eq (symbol-package s) pkg) (consider s)))
                   (do-external-symbols (s pkg) (consider s)))))))
        ;; Unqualified completion in glish-user + package names
        (t
         (let ((up (string-upcase token))
               (pkg (or (find-package '#:glish-user) *package*)))
           (do-symbols (s pkg)
             (let ((name (symbol-name s)))
               (when (and (>= (length name) (length up))
                          (string= name up :end1 (length up))
                          (or (fboundp s) (boundp s) (special-operator-p s) (macro-function s)))
                 (push (string-downcase name) cands))))
           ;; Also offer package prefixes like glish.posix:
           (when (> (length up) 0)
             (dolist (p (list-all-packages))
               (dolist (pname (cons (package-name p) (package-nicknames p)))
                 (when (and (>= (length pname) (length up))
                            (string= pname up :end1 (length up)))
                   (push (concatenate 'string (string-downcase pname) ":") cands))))))))
      (let ((sorted (sort (delete-duplicates cands :test #'string=) #'string<)))
        (make-completion-result :start start :end cursor
                                :candidates sorted
                                :common-prefix (compute-common-prefix sorted)
                                :kind :lisp)))))

;;; Shell word boundary & command-position detection

(defun shell-word-break-p (c)
  (member c '(#\Space #\Tab #\Newline #\Return #\| #\& #\; #\( #\) #\< #\>)))

(defun find-shell-word-start (text cursor)
  (let ((i cursor))
    (loop while (and (> i 0) (not (shell-word-break-p (char text (1- i)))))
          do (decf i))
    i))

(defun at-command-position-p (text word-start)
  "Return T if WORD-START is in command position (start of input or after |, &&, ||, ;, &, (, newline)."
  (let ((i (1- word-start)))
    (loop while (and (>= i 0) (member (char text i) '(#\Space #\Tab)))
          do (decf i))
    (or (< i 0)
        (member (char text i) '(#\| #\& #\; #\( #\Newline)))))

(defun complete-variable (text word-start cursor state)
  (let* ((token (subseq text word-start cursor))
         (braced-p (and (>= (length token) 2) (char= (char token 1) #\{)))
         (prefix-str (if braced-p "${" "$"))
         (var-prefix (subseq token (length prefix-str)))
         (cands nil))
    (when state
      (maphash (lambda (k v)
                 (declare (ignore v))
                 (when (and (>= (length k) (length var-prefix))
                            (string= k var-prefix :end1 (length var-prefix)))
                   (push (concatenate 'string prefix-str k (if braced-p "}" "")) cands)))
               (glish.env::shell-vars-table state)))
    (let ((sorted (sort (delete-duplicates cands :test #'string=) #'string<)))
      (make-completion-result :start word-start :end cursor
                              :candidates sorted
                              :common-prefix (compute-common-prefix sorted)
                              :kind :var))))

(defun complete-command (text word-start cursor state)
  (let* ((prefix (subseq text word-start cursor))
         (plen (length prefix))
         (cands nil))
    ;; Builtins & defcmds
    (dolist (b (glish.builtins:builtin-names))
      (when (and (>= (length b) plen) (string= b prefix :end1 plen))
        (push b cands)))
    (dolist (d (glish.defcmd:defcmd-names))
      (when (and (>= (length d) plen) (string= d prefix :end1 plen))
        (push d cands)))
    ;; Aliases & functions
    (when state
      (maphash (lambda (k v)
                 (declare (ignore v))
                 (when (and (>= (length k) plen) (string= k prefix :end1 plen))
                   (push k cands)))
               (glish.env:shell-aliases state))
      (maphash (lambda (k v)
                 (declare (ignore v))
                 (when (and (>= (length k) plen) (string= k prefix :end1 plen))
                   (push k cands)))
               (glish.env:shell-functions state)))
    ;; Executables in PATH
    (let ((path-str (or (and state (glish.env:shell-var state "PATH"))
                        (glish.posix:shell-getenv "PATH")
                        "/usr/local/bin:/usr/bin:/bin")))
      (loop with s = 0
            with len = (length path-str)
            while (<= s len)
            do (let* ((colon (position #\: path-str :start s))
                      (dir (subseq path-str s (or colon len))))
                 (when (> (length dir) 0)
                   (dolist (entry (glish.eval::list-dir-entries dir))
                     (when (and (>= (length entry) plen)
                                (string= entry prefix :end1 plen))
                       (push entry cands))))
                 (if colon (setf s (1+ colon)) (return)))))
    (let ((sorted (sort (delete-duplicates cands :test #'string=) #'string<)))
      (make-completion-result :start word-start :end cursor
                              :candidates sorted
                              :common-prefix (compute-common-prefix sorted)
                              :kind :command))))

(defun complete-path (text word-start cursor state)
  (let* ((raw (subseq text word-start cursor))
         (home (or (and state (glish.env:shell-var state "HOME"))
                   (glish.posix:shell-getenv "HOME")
                   "/"))
         (tilde-p (and (>= (length raw) 2) (char= (char raw 0) #\~) (char= (char raw 1) #\/)))
         (expanded (if tilde-p (concatenate 'string home (subseq raw 1)) raw))
         (slash (position #\/ expanded :from-end t))
         (dir-part (if slash (subseq expanded 0 (1+ slash)) ""))
         (base-prefix (if slash (subseq expanded (1+ slash)) expanded))
         (disp-prefix (if slash
                          (if tilde-p
                              (subseq raw 0 (1+ (position #\/ raw :from-end t)))
                              dir-part)
                          ""))
         (cwd (or (and state (glish.env:shell-cwd state)) (glish.posix:shell-getcwd)))
         (fs-dir (cond
                   ((zerop (length dir-part)) cwd)
                   ((char= (char dir-part 0) #\/) dir-part)
                   (t (glish.eval::join-path cwd dir-part))))
         (show-dot-p (and (> (length base-prefix) 0) (char= (char base-prefix 0) #\.)))
         (blen (length base-prefix))
         (cands nil))
    (dolist (entry (glish.eval::list-dir-entries fs-dir))
      (when (and (or show-dot-p (char/= (char entry 0) #\.))
                 (>= (length entry) blen)
                 (string= entry base-prefix :end1 blen))
        (let* ((full-fs (glish.eval::join-path fs-dir entry))
               (suffix (if (glish.eval::path-is-dir-p full-fs) "/" "")))
          (push (concatenate 'string disp-prefix entry suffix) cands))))
    (let ((sorted (sort cands #'string<)))
      (make-completion-result :start word-start :end cursor
                              :candidates sorted
                              :common-prefix (compute-common-prefix sorted)
                              :kind :path))))

(defun find-command-name-before (text word-start)
  "Find the command name at the start of the current simple command containing WORD-START."
  (let ((i (1- word-start)))
    ;; Scan back to command boundary
    (loop while (and (>= i 0) (not (member (char text i) '(#\| #\& #\; #\( #\Newline))))
          do (decf i))
    (incf i)
    (loop while (and (< i word-start) (member (char text i) '(#\Space #\Tab)))
          do (incf i))
    (let ((st i))
      (loop while (and (< i word-start) (not (shell-word-break-p (char text i))))
            do (incf i))
      (when (> i st)
        (subseq text st i)))))

(defun complete-input (text cursor state &key lisp-mode-p)
  "Compute context-aware completion candidates at CURSOR in TEXT."
  (let ((c (max 0 (min cursor (length text)))))
    (cond
      ((or lisp-mode-p (inside-quasiquote-lisp-p text c))
       (complete-lisp-symbol text c))
      (t
       (let* ((wstart (find-shell-word-start text c))
              (word (subseq text wstart c)))
         (cond
           ((and (> (length word) 0) (char= (char word 0) #\$))
            (complete-variable text wstart c state))
           ((and (at-command-position-p text wstart)
                 (not (find #\/ word))
                 (not (and (> (length word) 0) (char= (char word 0) #\~))))
            (complete-command text wstart c state))
           ((and (> (length word) 0) (char= (char word 0) #\-))
            (let* ((cmd-name (find-command-name-before text wstart))
                   (flags (and cmd-name (glish.defcmd:defcmd-flag-completions cmd-name word))))
              (if flags
                  (make-completion-result :start wstart :end c
                                          :candidates flags
                                          :common-prefix (compute-common-prefix flags)
                                          :kind :command)
                  (complete-path text wstart c state))))
           (t
            (complete-path text wstart c state))))))))
