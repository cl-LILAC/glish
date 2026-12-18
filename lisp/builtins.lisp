;;;; builtins.lisp — Core shell builtins, bash-source bridge, and Lisp pipeline helpers

(in-package #:glish.builtins)

(declaim (special glish.editor:*editor-mode*))

(defvar *builtins* (make-hash-table :test #'equal)
  "Registry mapping builtin command names to (lambda (args state) -> exit-code).")

(defun find-builtin (name)
  (gethash name *builtins*))

(defun builtin-names ()
  (let ((names nil))
    (maphash (lambda (k v) (declare (ignore v)) (push k names)) *builtins*)
    (sort names #'string<)))

(defvar *builtin-usage* (make-hash-table :test #'equal))

(defmacro define-builtin (name (args-var state-var &optional usage) &body body)
  "Register a builtin with optional shell argument syntax and a docstring."
  (let ((name-str (if (stringp name) name (string-downcase (symbol-name name))))
        (doc (when (and (rest body) (stringp (first body))) (pop body))))
    `(setf (gethash ,name-str *builtin-usage*)
           ,(if usage (format nil "~A ~A" name-str usage) name-str)
           (gethash ,name-str *builtins*)
           (lambda (,args-var ,state-var)
             ,@(when doc (list doc))
             (declare (ignorable ,args-var ,state-var))
             (block nil
               ,@body)))))

(defun out-stream ()
  (or glish.eval:*pipe-output-stream* *standard-output*))

(defun err-stream ()
  (or glish.eval:*pipe-error-stream* *error-output*))

;;; Basic builtins

(define-builtin "true" (args state)
  "Return success."
  0)
(define-builtin ":" (args state)
  "Ignore arguments and return success."
  0)
(define-builtin "false" (args state)
  "Return failure."
  1)

(defun octal-digit-val (c)
  (and c (char<= #\0 c #\7) (- (char-code c) (char-code #\0))))

(defun hex-digit-val (c)
  (and c (digit-char-p c 16)))

(defun unescape-backslash-string (str)
  "Interpret standard echo -e / printf backslash escapes (including octal \\0NNN and \\xHH)."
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
                         (#\x
                          (let ((v 0) (cnt 0))
                            (loop while (and (< cnt 2) (< i len) (hex-digit-val (char str i)))
                                  do (setf v (+ (* v 16) (hex-digit-val (char str i))))
                                     (incf i) (incf cnt))
                            (if (> cnt 0)
                                (write-char (code-char v) out)
                                (progn (write-char #\\ out) (write-char #\x out)))))
                         ((#\0 #\1 #\2 #\3 #\4 #\5 #\6 #\7)
                          (let* ((max-extra (if (char= n #\0) 3 2))
                                 (v (octal-digit-val n))
                                 (cnt 0))
                            (loop while (and (< cnt max-extra) (< i len) (octal-digit-val (char str i)))
                                  do (setf v (+ (* v 8) (octal-digit-val (char str i))))
                                     (incf i) (incf cnt))
                            (write-char (code-char (logand v #xFF)) out)))
                         (otherwise
                          (write-char #\\ out)
                          (write-char n out))))
                     (progn
                       (write-char c out)
                       (incf i))))))))

(define-builtin "echo" (args state "[-n] [-e|-E] [WORD...]")
  "Print words separated by spaces. Use -n to omit the newline."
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

(define-builtin "printf" (args state "FORMAT [ARG...]")
  "Print arguments using a format string."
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
  "Print the current working directory."
  (write-line (shell-cwd state) (out-stream))
  (finish-output (out-stream))
  0)

(define-builtin "cd" (args state "[DIR|-]")
  "Change directory. Use - for the previous directory or omit DIR for HOME."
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

(define-builtin "export" (args state "[NAME[=VALUE]...]")
  "List the environment or export variables to child processes."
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

(define-builtin "unset" (args state "[-f|-v] NAME...")
  "Remove shell functions (-f) or variables (-v)."
  (let ((func-mode nil))
    (dolist (arg args)
      (cond
        ((string= arg "-f") (setf func-mode t))
        ((string= arg "-v") (setf func-mode nil))
        (func-mode (unset-shell-function state arg))
        (t (unset-shell-var state arg))))
    0))

(define-builtin "local" (args state "NAME[=VALUE]...")
  "Declare variables local to the current function."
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

(define-builtin "alias" (args state "[NAME[=COMMAND]...]")
  "Define aliases or show their expansions."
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

(define-builtin "unalias" (args state "NAME...|-a")
  "Remove named aliases or all aliases with -a."
  (dolist (arg args)
    (if (string= arg "-a")
        (clrhash (shell-aliases state))
        (unset-shell-alias state arg)))
  0)

;;; Control flow builtins

(define-builtin "exit" (args state "[STATUS]")
  "Exit the shell with the given status."
  (let ((code (if args
                  (or (ignore-errors (parse-integer (first args))) 2)
                  (shell-last-status state))))
    (setf (shell-exit-requested-p state) t
          (shell-exit-code state) code)
    (signal 'glish.eval:shell-exit-signal :code code)
    code))

(define-builtin "return" (args state "[STATUS]")
  "Return from the current function."
  (let ((code (if args
                  (or (ignore-errors (parse-integer (first args))) 2)
                  (shell-last-status state))))
    (signal 'glish.eval:shell-return-signal :code code)
    code))

(define-builtin "break" (args state "[N]")
  "Exit N enclosing loops (default one)."
  (let ((n (if args (max 1 (or (ignore-errors (parse-integer (first args))) 1)) 1)))
    (signal 'glish.eval:shell-break-signal :levels n)
    0))

(define-builtin "continue" (args state "[N]")
  "Start the next iteration of an enclosing loop."
  (let ((n (if args (max 1 (or (ignore-errors (parse-integer (first args))) 1)) 1)))
    (signal 'glish.eval:shell-continue-signal :levels n)
    0))

(define-builtin "shift" (args state "[N]")
  "Discard the first N positional arguments (default one)."
  (let* ((n (if args (or (ignore-errors (parse-integer (first args))) 1) 1))
         (params (shell-positional-params state)))
    (if (or (< n 0) (> n (length params)))
        1
        (progn
          (setf (shell-positional-params state) (nthcdr n params))
          0))))

(define-builtin "set" (args state "[-e|+e] [-o|+o OPTION] [-- ARG...]")
  "Set positional arguments or shell options (pipefail, vi, emacs)."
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
                  (cond
                    ((string= (second rest) "pipefail")
                     (setf (getf (shell-options state) :pipefail) t))
                    ((string= (second rest) "vi")
                     (setf (getf (shell-options state) :vi) t
                           glish.editor:*editor-mode* :vi))
                    ((string= (second rest) "emacs")
                     (setf (getf (shell-options state) :vi) nil
                           glish.editor:*editor-mode* :emacs)))
                  (setf rest (cddr rest)))
                 ((and (string= a "+o") (second rest))
                  (cond
                    ((string= (second rest) "pipefail")
                     (setf (getf (shell-options state) :pipefail) nil))
                    ((string= (second rest) "vi")
                     (setf (getf (shell-options state) :vi) nil
                           glish.editor:*editor-mode* :emacs)))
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

(define-builtin "test" (args state "EXPRESSION")
  "Test a file, string or numeric condition."
  (if (eval-test-expr args state) 0 1))

(define-builtin "[" (args state "EXPRESSION ]")
  "Test a file, string or numeric condition."
  (unless (and args (string= (car (last args)) "]"))
    (format (err-stream) "glish: [: missing ']'~%")
    (return-from nil 2))
  (if (eval-test-expr (butlast args) state) 0 1))

;;; $PATH command cache & introspection

(defvar *path-cache* nil
  "Cached PATH executable table (PATH-CACHE struct) shared by find-in-path, syntax highlighting, and completion.")

(defvar *path-cache-ttl-seconds* 5
  "Seconds before re-checking PATH directory mtimes on cache hit.")

(defvar *path-cache-rebuilds* 0
  "Monotonic count of PATH cache rebuilds (useful for diagnostics and tests).")

(defstruct path-cache
  (path-str       ""  :type string)
  (cwd            ""  :type string)
  (has-relative-p nil)
  (dir-mtimes     nil :type list)
  (built-at       0   :type integer)
  (commands       (make-hash-table :test #'equal))
  (sorted-names   nil :type list)
  (sorted-ready-p nil))

(defun invalidate-path-cache ()
  "Clear the cached $PATH executable table so the next lookup rescans $PATH."
  (setf *path-cache* nil)
  t)

(defun executable-regular-file-p (path)
  (handler-case
      (let ((st (sb-posix:stat path)))
        (and (sb-posix:s-isreg (sb-posix:stat-mode st))
             (not (zerop (logand (sb-posix:stat-mode st) #o111)))))
    (error () nil)))

(defun dir-mtime-safe (dir)
  (handler-case
      (let ((st (sb-posix:stat dir)))
        (when (sb-posix:s-isdir (sb-posix:stat-mode st))
          (sb-posix:stat-mtime st)))
    (error () nil)))

(defun effective-path-string (state)
  (or (and state (shell-var state "PATH"))
      (glish.posix:shell-getenv "PATH")
      "/usr/local/bin:/usr/bin:/bin"))

(defun split-path-dirs (path-str)
  (let ((dirs nil)
        (start 0)
        (len (length path-str)))
    (loop while (<= start len)
          do (let* ((colon (position #\: path-str :start start))
                    (raw (subseq path-str start (or colon len))))
               (push (if (zerop (length raw)) "." raw) dirs)
               (if colon (setf start (1+ colon)) (return))))
    (nreverse dirs)))

(defun resolve-path-dir (dir cwd)
  (if (and (> (length dir) 0) (char= (char dir 0) #\/))
      dir
      (glish.eval::join-path cwd dir)))

(defun build-path-cache (path-str cwd)
  (let* ((dirs (split-path-dirs path-str))
         (has-rel nil)
         (mtimes nil)
         (cmds (make-hash-table :test #'equal :size 512)))
    (dolist (dir dirs)
      (let* ((rel-p (not (and (> (length dir) 0) (char= (char dir 0) #\/))))
             (fs-dir (resolve-path-dir dir cwd))
             (mt (dir-mtime-safe fs-dir)))
        (when rel-p (setf has-rel t))
        (push (cons fs-dir mt) mtimes)
        (when mt
          (let ((dp nil))
            (handler-case
                (unwind-protect
                     (progn
                       (setf dp (sb-posix:opendir fs-dir))
                       (loop for dirent = (sb-posix:readdir dp)
                             until (sb-alien:null-alien dirent)
                             do (let ((name (sb-posix:dirent-name dirent)))
                                  (unless (or (string= name ".")
                                              (string= name "..")
                                              (gethash name cmds))
                                    (let ((fs-cand (glish.eval::join-path fs-dir name)))
                                      (when (executable-regular-file-p fs-cand)
                                        (setf (gethash name cmds)
                                              (glish.eval::join-path dir name))))))))
                  (when dp (sb-posix:closedir dp)))
              (error () nil))))))
    (incf *path-cache-rebuilds*)
    (make-path-cache :path-str path-str
                     :cwd (if has-rel cwd "")
                     :has-relative-p has-rel
                     :dir-mtimes (nreverse mtimes)
                     :built-at (get-internal-real-time)
                     :commands cmds)))

(defun path-cache-mtimes-valid-p (cache)
  (loop for (fs-dir . old-mt) in (path-cache-dir-mtimes cache)
        always (eql old-mt (dir-mtime-safe fs-dir))))

(defun ensure-path-cache (state &key check-mtimes-p)
  (let* ((path-str (effective-path-string state))
         (cwd (if state (shell-cwd state) (glish.posix:shell-getcwd)))
         (cache *path-cache*)
         (now (get-internal-real-time))
         (ttl-units (* *path-cache-ttl-seconds* internal-time-units-per-second)))
    (when (and cache
               (string= path-str (path-cache-path-str cache))
               (or (not (path-cache-has-relative-p cache))
                   (string= cwd (path-cache-cwd cache))))
      (when (and (not check-mtimes-p)
                 (< (- now (path-cache-built-at cache)) ttl-units))
        (return-from ensure-path-cache cache))
      (when (path-cache-mtimes-valid-p cache)
        (setf (path-cache-built-at cache) now)
        (return-from ensure-path-cache cache)))
    (setf *path-cache* (build-path-cache path-str cwd))))

(defun command-in-path-p (name state)
  "Fast O(1) cached predicate checking whether NAME is an executable in $PATH (zero syscalls within TTL)."
  (if (find #\/ name)
      (let ((st (if state
                    (path-stat-safe name state)
                    (handler-case (sb-posix:stat name) (error () nil)))))
        (and st (sb-posix:s-isreg (sb-posix:stat-mode st))
             (not (zerop (logand (sb-posix:stat-mode st) #o111)))))
      (let ((cache (ensure-path-cache state)))
        (not (null (gethash name (path-cache-commands cache)))))))

(defun path-command-names (state)
  "Return a cached sorted list of executable command names discovered in $PATH."
  (let ((cache (ensure-path-cache state)))
    (unless (path-cache-sorted-ready-p cache)
      (let ((names nil))
        (maphash (lambda (k v) (declare (ignore v)) (push k names))
                 (path-cache-commands cache))
        (setf (path-cache-sorted-names cache) (sort names #'string<)
              (path-cache-sorted-ready-p cache) t)))
    (path-cache-sorted-names cache)))

(defun find-in-path (name state)
  "Resolve executable NAME via $PATH cache (verifying hit on disk or refreshing on mtime change)."
  (if (find #\/ name)
      (let ((st (if state
                    (path-stat-safe name state)
                    (handler-case (sb-posix:stat name) (error () nil)))))
        (when (and st (sb-posix:s-isreg (sb-posix:stat-mode st))
                   (not (zerop (logand (sb-posix:stat-mode st) #o111))))
          name))
      (let* ((cache (ensure-path-cache state))
             (found (gethash name (path-cache-commands cache))))
        (if found
            (let ((fs-found (if (and (> (length found) 0) (char= (char found 0) #\/))
                                found
                                (glish.eval::join-path
                                 (if state (shell-cwd state) (glish.posix:shell-getcwd))
                                 found))))
              (if (executable-regular-file-p fs-found)
                  found
                  (progn
                    (invalidate-path-cache)
                    (gethash name (path-cache-commands (ensure-path-cache state))))))
            (let ((refreshed (ensure-path-cache state :check-mtimes-p t)))
              (gethash name (path-cache-commands refreshed)))))))

(define-builtin "rehash" (args state)
  "Rebuild the executable cache from PATH."
  (invalidate-path-cache)
  (ensure-path-cache state)
  0)

(define-builtin "type" (args state "NAME...")
  "Show how each command name resolves."
  (let ((status 0))
    (dolist (name args status)
      (cond
        ((shell-alias state name)
         (format (out-stream) "~A is aliased to `~A'~%" name (shell-alias state name)))
        ((shell-function state name)
         (format (out-stream) "~A is a shell function~%" name))
        ((find-builtin name)
         (format (out-stream) "~A is a glish builtin~%" name))
        (t
         (let ((found (find-in-path name state)))
           (if found
               (format (out-stream) "~A is ~A~%" name found)
               (progn
                 (format (err-stream) "glish: type: ~A: not found~%" name)
                 (setf status 1)))))))))

(define-builtin "which" (args state "NAME...")
  "Find executables on PATH."
  (let ((status 0))
    (dolist (name args status)
      (let ((found (find-in-path name state)))
        (if found
            (write-line found (out-stream))
            (setf status 1))))))

(define-builtin "eval" (args state "WORD...")
  "Join words and evaluate them as shell input."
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

(define-builtin "source" (args state "FILE [ARG...]")
  "Run a Glish script in the current shell."
  (builtin-source-impl args state))
(define-builtin "." (args state "FILE [ARG...]")
  "Run a Glish script in the current shell."
  (builtin-source-impl args state))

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

(define-builtin "bash-source" (args state "FILE [ARG...]")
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

;;; Job control builtins (jobs, fg, bg, wait, kill)

(define-builtin "jobs" (args state "[-l|-p]")
  "List jobs with details (-l) or process group IDs (-p)."
  (glish.jobs:reap-jobs)
  (let ((pids-only (member "-p" args :test #'string=))
        (long-p (member "-l" args :test #'string=))
        (s (out-stream)))
    (dolist (j (glish.jobs:list-jobs))
      (cond
        (pids-only
         (format s "~D~%" (glish.jobs:job-pgid j)))
        (long-p
         (format s "[~D] ~D ~:(~A~)   ~A~%"
                 (glish.jobs:job-id j)
                 (glish.jobs:job-pgid j)
                 (glish.jobs:job-status j)
                 (glish.jobs:job-command j)))
        (t
         (format s "[~D] ~:(~A~)   ~A~%"
                 (glish.jobs:job-id j)
                 (glish.jobs:job-status j)
                 (glish.jobs:job-command j)))))
    (finish-output s)
    0))

(define-builtin "fg" (args state "[%JOB]")
  "Resume a job in the foreground."
  (glish.jobs:continue-job-foreground (first args) :err-stream (err-stream)))

(define-builtin "bg" (args state "[%JOB]")
  "Resume a job in the background."
  (glish.jobs:continue-job-background (first args) :err-stream (err-stream)))

(define-builtin "wait" (args state "[PID|%JOB...]")
  "Wait for the given jobs or all background jobs."
  (if (null args)
      (glish.jobs:wait-for-job-spec nil)
      (let ((rc 0))
        (dolist (spec args rc)
          (setf rc (glish.jobs:wait-for-job-spec spec))))))

(defun parse-signal-arg (arg)
  (let ((s (string-upcase (if (and (> (length arg) 0) (char= (char arg 0) #\-))
                              (subseq arg 1)
                              arg))))
    (when (and (>= (length s) 3) (string= s "SIG" :end1 3))
      (setf s (subseq s 3)))
    (cond
      ((and (> (length s) 0) (every #'digit-char-p s)) (parse-integer s))
      ((string= s "HUP")  glish.posix:+sighup+)
      ((string= s "INT")  glish.posix:+sigint+)
      ((string= s "QUIT") glish.posix:+sigquit+)
      ((string= s "KILL") glish.posix:+sigkill+)
      ((string= s "PIPE") glish.posix:+sigpipe+)
      ((string= s "TERM") glish.posix:+sigterm+)
      ((string= s "CONT") glish.posix:+sigcont+)
      ((string= s "TSTP") glish.posix:+sigtstp+)
      (t nil))))

(define-builtin "kill" (args state "[-SIGNAL|-s SIGNAL] PID|%JOB...")
  "Send a signal to processes or jobs (default TERM)."
  (when (null args)
    (format (err-stream) "glish: kill: usage: kill [-SIG] pid|%job...~%")
    (return-from nil 2))
  (let ((sig glish.posix:+sigterm+)
        (targets args))
    (cond
      ((and (string= (first targets) "-s") (second targets))
       (let ((parsed (parse-signal-arg (second targets))))
         (unless parsed
           (format (err-stream) "glish: kill: unknown signal ~A~%" (second targets))
           (return-from nil 1))
         (setf sig parsed targets (cddr targets))))
      ((and (> (length (first targets)) 1) (char= (char (first targets) 0) #\-))
       (let ((parsed (parse-signal-arg (first targets))))
         (unless parsed
           (format (err-stream) "glish: kill: unknown signal ~A~%" (first targets))
           (return-from nil 1))
         (setf sig parsed targets (rest targets)))))
    (let ((rc 0))
      (dolist (tgt targets rc)
        (handler-case
            (unless (zerop (glish.jobs:kill-job-spec tgt sig))
              (format (err-stream) "glish: kill: ~A: no such process or job~%" tgt)
              (setf rc 1))
          (error (e)
            (format (err-stream) "glish: kill: ~A: ~A~%" tgt e)
            (setf rc 1)))))))

(define-builtin "history" (args state "[N]")
  "Show the most recent N commands (default 50)."
  (let ((store glish.history::*active-history*)
        (s (out-stream)))
    (when store
      (let* ((count (if (and args (every #'digit-char-p (first args)))
                        (parse-integer (first args))
                        50))
             (entries (glish.history:recent-history store count))
             (total (length (glish.history:history-entries store)))
             (start-num (max 1 (1+ (- total (length entries))))))
        (loop for entry in entries
              for num from start-num
              do (format s "~5D  ~A~%" num (glish.history:history-entry-cmd entry)))))
    (finish-output s)
    0))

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
