;;;; builtins.lisp — Core shell builtins, bash-source bridge, and Lisp pipeline helpers

(in-package #:glish.builtins)

(defvar *builtins* (make-hash-table :test #'equal)
  "Registry mapping builtin command names to (lambda (args state) -> exit-code).")

(defun find-builtin (name)
  (gethash name *builtins*))

(defun builtin-names ()
  (let ((names nil))
    (maphash (lambda (k v) (declare (ignore v)) (push k names)) *builtins*)
    (sort names #'string<)))

(defmacro define-builtin (name (args-var state-var) &body body)
  (let ((name-str (if (stringp name) name (string-downcase (symbol-name name)))))
    `(setf (gethash ,name-str *builtins*)
           (lambda (,args-var ,state-var)
             (declare (ignorable ,args-var ,state-var))
             (block nil
               ,@body)))))

(defun out-stream ()
  (or glish.eval:*pipe-output-stream* *standard-output*))

(defun err-stream ()
  (or glish.eval:*pipe-error-stream* *error-output*))

;;; Basic builtins

(define-builtin "true" (args state) 0)
(define-builtin ":" (args state) 0)
(define-builtin "false" (args state) 1)

(defun unescape-backslash-string (str)
  "Interpret standard echo -e / printf backslash escapes."
  (with-output-to-string (out)
    (let ((len (length str))
          (i 0))
      (loop while (< i len)
            do (let ((c (char str i)))
                 (if (and (char= c #\\) (< (1+ i) len))
                     (let ((n (char str (1+ i))))
                       (incf i 2)
                       (case n
                         (#\n (write-char #\Newline out))
                         (#\t (write-char #\Tab out))
                         (#\r (write-char #\Return out))
                         (#\\ (write-char #\\ out))
                         (#\a (write-char (code-char 7) out))
                         (#\b (write-char #\Backspace out))
                         (#\e (write-char (code-char 27) out))
                         (#\f (write-char #\Page out))
                         (#\v (write-char (code-char 11) out))
                         (#\0 (write-char #\Nul out))
                         (otherwise
                          (write-char #\\ out)
                          (write-char n out))))
                     (progn
                       (write-char c out)
                       (incf i))))))))

(define-builtin "echo" (args state)
  (let ((newline-p t)
        (escape-p nil)
        (rest args))
    (loop while (and rest
                     (> (length (first rest)) 1)
                     (char= (char (first rest) 0) #\-)
                     (every (lambda (c) (member c '(#\n #\e #\E)))
                            (subseq (first rest) 1)))
          do (loop for c across (subseq (first rest) 1)
                   do (case c
                        (#\n (setf newline-p nil))
                        (#\e (setf escape-p t))
                        (#\E (setf escape-p nil))))
             (setf rest (rest rest)))
    (let ((s (out-stream)))
      (loop for item in rest
            for idx from 0
            do (when (> idx 0) (write-char #\Space s))
               (write-string (if escape-p (unescape-backslash-string item) item) s))
      (when newline-p (terpri s))
      (finish-output s))
    0))

(define-builtin "printf" (args state)
  (when (null args)
    (return-from nil 0))
  (let* ((fmt (unescape-backslash-string (first args)))
         (vals (rest args))
         (vi 0)
         (vlen (length vals))
         (s (out-stream)))
    (labels ((next-arg ()
               (if (< vi vlen)
                   (prog1 (nth vi vals) (incf vi))
                   ""))
             (render-once ()
               (let ((len (length fmt))
                     (i 0))
                 (loop while (< i len)
                       do (let ((c (char fmt i)))
                            (if (and (char= c #\%) (< (1+ i) len))
                                (let ((spec (char fmt (1+ i))))
                                  (incf i 2)
                                  (case spec
                                    (#\% (write-char #\% s))
                                    (#\s (write-string (next-arg) s))
                                    ((#\d #\i)
                                     (let ((n (or (ignore-errors (parse-integer (next-arg))) 0)))
                                       (format s "~D" n)))
                                    (#\x
                                     (let ((n (or (ignore-errors (parse-integer (next-arg))) 0)))
                                       (format s "~(~X~)" n)))
                                    (#\X
                                     (let ((n (or (ignore-errors (parse-integer (next-arg))) 0)))
                                       (format s "~X" n)))
                                    (otherwise
                                     (write-char #\% s)
                                     (write-char spec s))))
                                (progn
                                  (write-char c s)
                                  (incf i))))))))
      (render-once)
      (loop while (and (> vi 0) (< vi vlen))
            do (render-once)))
    (finish-output s)
    0))

(define-builtin "pwd" (args state)
  (write-line (shell-cwd state) (out-stream))
  (finish-output (out-stream))
  0)

(define-builtin "cd" (args state)
  (let* ((target (cond
                   ((null args) (or (shell-var state "HOME") "/"))
                   ((string= (first args) "-")
                    (or (shell-var state "OLDPWD")
                        (progn
                          (format (err-stream) "glish: cd: OLDPWD not set~%")
                          (return-from nil 1))))
                   (t (first args))))
         (old-pwd (shell-cwd state))
         (print-p (and args (string= (first args) "-"))))
    (handler-case
        (progn
          (glish.posix:shell-chdir target)
          (let ((new-pwd (sync-cwd-from-os state)))
            (set-shell-var state "OLDPWD" old-pwd :export-p t)
            (when print-p
              (write-line new-pwd (out-stream))
              (finish-output (out-stream)))
            0))
      (error (e)
        (format (err-stream) "glish: cd: ~A: ~A~%" target e)
        1))))

;;; Environment & scope builtins

(define-builtin "export" (args state)
  (if (null args)
      (progn
        (dolist (entry (sort (exported-env-list state) #'string<))
          (format (out-stream) "export ~A~%" entry))
        0)
      (progn
        (dolist (arg args)
          (unless (string= arg "-p")
            (let ((eq-pos (position #\= arg)))
              (if eq-pos
                  (export-shell-var state (subseq arg 0 eq-pos) (subseq arg (1+ eq-pos)))
                  (export-shell-var state arg)))))
        0)))

(define-builtin "unset" (args state)
  (let ((func-mode nil))
    (dolist (arg args)
      (cond
        ((string= arg "-f") (setf func-mode t))
        ((string= arg "-v") (setf func-mode nil))
        (func-mode (unset-shell-function state arg))
        (t (unset-shell-var state arg))))
    0))

(define-builtin "local" (args state)
  (handler-case
      (progn
        (dolist (arg args)
          (let ((eq-pos (position #\= arg)))
            (if eq-pos
                (local-shell-var state (subseq arg 0 eq-pos) (subseq arg (1+ eq-pos)))
                (local-shell-var state arg))))
        0)
    (error (e)
      (format (err-stream) "glish: ~A~%" e)
      1)))

(define-builtin "alias" (args state)
  (if (null args)
      (let ((pairs nil))
        (maphash (lambda (k v) (push (cons k v) pairs)) (shell-aliases state))
        (dolist (p (sort pairs #'string< :key #'car))
          (format (out-stream) "alias ~A='~A'~%" (car p) (cdr p)))
        0)
      (let ((status 0))
        (dolist (arg args status)
          (let ((eq-pos (position #\= arg)))
            (if eq-pos
                (set-shell-alias state (subseq arg 0 eq-pos) (subseq arg (1+ eq-pos)))
                (let ((val (shell-alias state arg)))
                  (if val
                      (format (out-stream) "alias ~A='~A'~%" arg val)
                      (progn
                        (format (err-stream) "glish: alias: ~A: not found~%" arg)
                        (setf status 1))))))))))

(define-builtin "unalias" (args state)
  (dolist (arg args)
    (if (string= arg "-a")
        (clrhash (shell-aliases state))
        (unset-shell-alias state arg)))
  0)

;;; Control flow builtins

(define-builtin "exit" (args state)
  (let ((code (if args
                  (or (ignore-errors (parse-integer (first args))) 2)
                  (shell-last-status state))))
    (setf (shell-exit-requested-p state) t
          (shell-exit-code state) code)
    (signal 'glish.eval:shell-exit-signal :code code)
    code))

(define-builtin "return" (args state)
  (let ((code (if args
                  (or (ignore-errors (parse-integer (first args))) 2)
                  (shell-last-status state))))
    (signal 'glish.eval:shell-return-signal :code code)
    code))

(define-builtin "break" (args state)
  (let ((n (if args (max 1 (or (ignore-errors (parse-integer (first args))) 1)) 1)))
    (signal 'glish.eval:shell-break-signal :levels n)
    0))

(define-builtin "continue" (args state)
  (let ((n (if args (max 1 (or (ignore-errors (parse-integer (first args))) 1)) 1)))
    (signal 'glish.eval:shell-continue-signal :levels n)
    0))

(define-builtin "shift" (args state)
  (let* ((n (if args (or (ignore-errors (parse-integer (first args))) 1) 1))
         (params (shell-positional-params state)))
    (if (or (< n 0) (> n (length params)))
        1
        (progn
          (setf (shell-positional-params state) (nthcdr n params))
          0))))

(define-builtin "set" (args state)
  (let ((rest args))
    (loop while rest
          do (let ((a (first rest)))
               (cond
                 ((string= a "--")
                  (setf (shell-positional-params state) (copy-list (rest rest)))
                  (return))
                 ((string= a "-e")
                  (setf (getf (shell-options state) :errexit) t)
                  (setf rest (rest rest)))
                 ((string= a "+e")
                  (setf (getf (shell-options state) :errexit) nil)
                  (setf rest (rest rest)))
                 ((and (string= a "-o") (second rest))
                  (when (string= (second rest) "pipefail")
                    (setf (getf (shell-options state) :pipefail) t))
                  (setf rest (cddr rest)))
                 ((and (string= a "+o") (second rest))
                  (when (string= (second rest) "pipefail")
                    (setf (getf (shell-options state) :pipefail) nil))
                  (setf rest (cddr rest)))
                 (t
                  (setf (shell-positional-params state) (copy-list rest))
                  (return)))))
    0))

;;; test / [

(defun path-stat-safe (path state)
  (let ((resolved (if (and (> (length path) 0) (char= (char path 0) #\/))
                      path
                      (concatenate 'string (shell-cwd state) "/" path))))
    (handler-case (sb-posix:stat resolved)
      (error () nil))))

(defun eval-test-expr (tokens state)
  "Evaluate a POSIX test/[ expression list, returning T or NIL."
  (labels ((parse-or (toks)
             (multiple-value-bind (lhs rest) (parse-and toks)
               (loop while (and rest (string= (first rest) "-o"))
                     do (multiple-value-bind (rhs rest2) (parse-and (rest rest))
                          (setf lhs (or lhs rhs) rest rest2)))
               (values lhs rest)))
           (parse-and (toks)
             (multiple-value-bind (lhs rest) (parse-not toks)
               (loop while (and rest (string= (first rest) "-a"))
                     do (multiple-value-bind (rhs rest2) (parse-not (rest rest))
                          (setf lhs (and lhs rhs) rest rest2)))
               (values lhs rest)))
           (parse-not (toks)
             (if (and toks (string= (first toks) "!"))
                 (multiple-value-bind (val rest) (parse-not (rest toks))
                   (values (not val) rest))
                 (parse-primary toks)))
           (parse-primary (toks)
             (cond
               ((null toks) (values nil nil))
               ((string= (first toks) "(")
                (multiple-value-bind (val rest) (parse-or (rest toks))
                  (if (and rest (string= (first rest) ")"))
                      (values val (rest rest))
                      (values val rest))))
               ;; Binary operators
               ((and (>= (length toks) 3)
                     (member (second toks)
                             '("=" "==" "!=" "-eq" "-ne" "-lt" "-le" "-gt" "-ge")
                             :test #'string=))
                (let ((a (first toks))
                      (op (second toks))
                      (b (third toks)))
                  (values
                   (cond
                     ((or (string= op "=") (string= op "==")) (string= a b))
                     ((string= op "!=") (string/= a b))
                     (t
                      (let ((na (or (ignore-errors (parse-integer a)) 0))
                            (nb (or (ignore-errors (parse-integer b)) 0)))
                        (cond
                          ((string= op "-eq") (= na nb))
                          ((string= op "-ne") (/= na nb))
                          ((string= op "-lt") (< na nb))
                          ((string= op "-le") (<= na nb))
                          ((string= op "-gt") (> na nb))
                          ((string= op "-ge") (>= na nb))))))
                   (cdddr toks))))
               ;; Unary operators
               ((and (>= (length toks) 2)
                     (member (first toks)
                             '("-z" "-n" "-e" "-f" "-d" "-s" "-r" "-w" "-x")
                             :test #'string=))
                (let ((op (first toks))
                      (arg (second toks)))
                  (values
                   (cond
                     ((string= op "-z") (zerop (length arg)))
                     ((string= op "-n") (> (length arg) 0))
                     (t
                      (let ((st (path-stat-safe arg state)))
                        (and st
                             (cond
                               ((string= op "-e") t)
                               ((string= op "-f") (sb-posix:s-isreg (sb-posix:stat-mode st)))
                               ((string= op "-d") (sb-posix:s-isdir (sb-posix:stat-mode st)))
                               ((string= op "-s") (> (sb-posix:stat-size st) 0))
                               ((string= op "-r") (not (zerop (logand (sb-posix:stat-mode st) #o444))))
                               ((string= op "-w") (not (zerop (logand (sb-posix:stat-mode st) #o222))))
                               ((string= op "-x") (not (zerop (logand (sb-posix:stat-mode st) #o111)))))))))
                   (cddr toks))))
               ;; Single string: true iff non-empty
               (t (values (> (length (first toks)) 0) (rest toks))))))
    (multiple-value-bind (val rest) (parse-or tokens)
      (declare (ignore rest))
      val)))

(define-builtin "test" (args state)
  (if (eval-test-expr args state) 0 1))

(define-builtin "[" (args state)
  (unless (and args (string= (car (last args)) "]"))
    (format (err-stream) "glish: [: missing ']'~%")
    (return-from nil 2))
  (if (eval-test-expr (butlast args) state) 0 1))

;;; Introspection & dynamic evaluation

(defun find-in-path (name state)
  (if (find #\/ name)
      (let ((st (path-stat-safe name state)))
        (when (and st (sb-posix:s-isreg (sb-posix:stat-mode st))
                   (not (zerop (logand (sb-posix:stat-mode st) #o111))))
          name))
      (let ((path-str (or (shell-var state "PATH") "/usr/local/bin:/usr/bin:/bin")))
        (loop with start = 0
              with len = (length path-str)
              while (<= start len)
              do (let* ((colon (position #\: path-str :start start))
                        (dir (subseq path-str start (or colon len)))
                        (cand (concatenate 'string (if (zerop (length dir)) "." dir) "/" name))
                        (st (handler-case (sb-posix:stat cand) (error () nil))))
                   (when (and st (sb-posix:s-isreg (sb-posix:stat-mode st))
                              (not (zerop (logand (sb-posix:stat-mode st) #o111))))
                     (return cand))
                   (if colon (setf start (1+ colon)) (return nil)))))))

(define-builtin "type" (args state)
  (let ((status 0))
    (dolist (name args status)
      (cond
        ((shell-alias state name)
         (format (out-stream) "~A is aliased to `~A'~%" name (shell-alias state name)))
        ((shell-function state name)
         (format (out-stream) "~A is a shell function~%" name))
        ((find-builtin name)
         (format (out-stream) "~A is a glish builtin~%" name))
        ((find-in-path name state)
         (format (out-stream) "~A is ~A~%" name (find-in-path name state)))
        (t
         (format (err-stream) "glish: type: ~A: not found~%" name)
         (setf status 1))))))

(define-builtin "which" (args state)
  (let ((status 0))
    (dolist (name args status)
      (let ((found (find-in-path name state)))
        (if found
            (write-line found (out-stream))
            (setf status 1))))))

(define-builtin "eval" (args state)
  (if (null args)
      0
      (glish.eval:eval-string (format nil "~{~A~^ ~}" args) state)))

(defun read-file-string (path)
  (with-open-file (in path :direction :input :external-format :utf-8)
    (let ((buf (make-string (file-length in))))
      (let ((n (read-sequence buf in)))
        (subseq buf 0 n)))))

(defun builtin-source-impl (args state)
  (when (null args)
    (format (err-stream) "glish: source: filename argument required~%")
    (return-from builtin-source-impl 2))
  (let* ((file (first args))
         (resolved (if (and (> (length file) 0) (char= (char file 0) #\/))
                       file
                       (concatenate 'string (shell-cwd state) "/" file))))
    (handler-case
        (let ((content (read-file-string resolved))
              (saved-params (shell-positional-params state)))
          (when (rest args)
            (setf (shell-positional-params state) (rest args)))
          (unwind-protect
               (glish.eval:eval-string content state)
            (setf (shell-positional-params state) saved-params)))
      (error (e)
        (format (err-stream) "glish: source: ~A: ~A~%" file e)
        1))))

(define-builtin "source" (args state) (builtin-source-impl args state))
(define-builtin "." (args state) (builtin-source-impl args state))

;;; bash-source: Legacy Bash compatibility bridge (runs real bash, imports env + cwd delta)

(defun split-nul-records (str)
  (let ((recs nil)
        (start 0)
        (len (length str)))
    (loop for i from 0 below len
          when (char= (char str i) #\Nul)
            do (push (subseq str start i) recs)
               (setf start (1+ i)))
    (when (< start len)
      (push (subseq str start) recs))
    (nreverse recs)))

(define-builtin "bash-source" (args state)
  "Source a real GNU Bash script in /bin/bash and import resulting env + cwd changes into glish."
  (when (null args)
    (format (err-stream) "glish: bash-source: filename argument required~%")
    (return-from nil 2))
  (let* ((script (first args))
         (script-args (rest args))
         (wrapper "source \"$1\" \"${@:2}\"; __glish_rc=$?; printf '__GLISH_PWD__=%s\\0' \"$PWD\" >&3; env -0 >&3; exit $__glish_rc")
         (argv (append (list "/bin/bash" "-c" wrapper "--" script) script-args))
         (before-env (make-hash-table :test #'equal)))
    ;; Snapshot current exported env
    (dolist (entry (exported-env-list state))
      (let ((eq-pos (position #\= entry)))
        (when (and eq-pos (> eq-pos 0))
          (setf (gethash (subseq entry 0 eq-pos) before-env)
                (subseq entry (1+ eq-pos))))))
    (multiple-value-bind (rfd wfd) (glish.posix:make-pipe :cloexec-p t)
      (let ((pid nil)
            (snapshot ""))
        (unwind-protect
             (progn
               (setf pid (glish.posix:spawn-process
                          argv
                          :env (exported-env-list state)
                          :cwd (shell-cwd state)
                          :fd-actions (list (list :dup2 wfd 3))
                          :search-path-p nil
                          :reset-signals-p t))
               (ignore-errors (glish.posix:fd-close wfd))
               (setf wfd nil)
               (setf snapshot (glish.posix:fd-read-all-string rfd))
               (ignore-errors (glish.posix:fd-close rfd))
               (setf rfd nil))
          (when wfd (ignore-errors (glish.posix:fd-close wfd)))
          (when rfd (ignore-errors (glish.posix:fd-close rfd))))
        (let* ((wr (glish.posix:wait-pid pid))
               (rc (if (eq (glish.posix:wait-result-kind wr) :exited)
                       (glish.posix:wait-result-code wr)
                       1))
               (after-env (make-hash-table :test #'equal))
               (new-pwd nil))
          (dolist (rec (split-nul-records snapshot))
            (let ((eq-pos (position #\= rec)))
              (when (and eq-pos (> eq-pos 0))
                (let ((k (subseq rec 0 eq-pos))
                      (v (subseq rec (1+ eq-pos))))
                  (cond
                    ((string= k "__GLISH_PWD__") (setf new-pwd v))
                    ((member k '("_" "SHLVL" "OLDPWD") :test #'string=) nil)
                    (t (setf (gethash k after-env) v)))))))
          ;; Apply added/changed vars
          (maphash (lambda (k v)
                     (multiple-value-bind (old old-p) (gethash k before-env)
                       (when (or (not old-p) (string/= old v))
                         (export-shell-var state k v))))
                   after-env)
          ;; Unset removed vars
          (maphash (lambda (k v)
                     (declare (ignore v))
                     (unless (or (member k '("_" "SHLVL" "OLDPWD") :test #'string=)
                                 (nth-value 1 (gethash k after-env)))
                       (unset-shell-var state k)))
                   before-env)
          ;; Apply CWD change if any
          (when (and new-pwd (string/= new-pwd (shell-cwd state)))
            (ignore-errors
              (glish.posix:shell-chdir new-pwd)
              (sync-cwd-from-os state)))
          rc)))))

;;; Lisp-friendly pipeline helpers (re-exported to #:glish and #:glish-user)

(defun lines (&optional (input glish.eval:*pipe-input*))
  "Return a list of lines from INPUT (stream, string, or sequence; defaults to *PIPE-INPUT*)."
  (cond
    ((null input) nil)
    ((streamp input)
     (loop for line = (read-line input nil nil)
           while line
           collect line))
    ((stringp input)
     (with-input-from-string (s input)
       (lines s)))
    ((listp input) input)
    ((vectorp input) (coerce input 'list))
    (t (list (princ-to-string input)))))

(defun slurp (&optional (input glish.eval:*pipe-input*))
  "Read entire text from INPUT (stream, pathname, or string; defaults to *PIPE-INPUT*)."
  (cond
    ((null input) "")
    ((stringp input) input)
    ((pathnamep input) (read-file-string input))
    ((streamp input)
     (with-output-to-string (out)
       (let ((buf (make-string 4096)))
         (loop for n = (read-sequence buf input)
               while (> n 0)
               do (write-string buf out :end n)))))
    (t (with-output-to-string (out)
         (glish.eval:write-for-pipe input out)))))

(defun files (&optional (pattern "*") (dir (and *shell* (shell-cwd *shell*))))
  "Return a sorted list of paths matching shell glob PATTERN in DIR."
  (glish.eval::expand-glob pattern (or dir (glish.posix:shell-getcwd))))

(defun where (predicate &optional (seq glish.eval:*pipe-input*))
  "Filter SEQ (or *PIPE-INPUT*, reading lines if it is a stream) using PREDICATE."
  (let ((items (if (streamp seq) (lines seq) seq)))
    (remove-if-not predicate items)))

(defun select-fields (fn &optional (seq glish.eval:*pipe-input*))
  "Map FN across SEQ (or *PIPE-INPUT*, reading lines if it is a stream)."
  (let ((items (if (streamp seq) (lines seq) seq)))
    (map 'list fn items)))

(defun env-alist (&optional (state *shell*))
  "Return a sorted alist of (NAME . VALUE) for exported environment variables."
  (let ((entries (if state (exported-env-list state) (glish.posix:shell-environ)))
        (pairs nil))
    (dolist (e entries)
      (let ((eq-pos (position #\= e)))
        (when (and eq-pos (> eq-pos 0))
          (push (cons (subseq e 0 eq-pos) (subseq e (1+ eq-pos))) pairs))))
    (sort pairs #'string< :key #'car)))

(defun pwd-path (&optional (state *shell*))
  "Return the current working directory namestring."
  (if state (shell-cwd state) (glish.posix:shell-getcwd)))
