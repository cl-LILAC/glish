;;;; env.lisp — Shell state, variable scoping, exports, aliases, and functions

(in-package #:glish.env)

(defvar *shell* nil
  "The active SHELL-STATE for the current glish execution context.")

(defconstant +unset-sentinel+ '+glish-unset-sentinel+)

(defclass shell-state ()
  ((vars
    :initarg :vars
    :initform (make-hash-table :test #'equal)
    :accessor shell-vars-table)
   (exported
    :initarg :exported
    :initform (make-hash-table :test #'equal)
    :accessor shell-exported-table)
   (local-scopes
    :initarg :local-scopes
    :initform nil
    :accessor shell-local-scopes)
   (cwd
    :initarg :cwd
    :initform "/"
    :accessor shell-cwd)
   (last-status
    :initarg :last-status
    :initform 0
    :accessor shell-last-status)
   (last-bg-pid
    :initarg :last-bg-pid
    :initform nil
    :accessor shell-last-bg-pid)
   (positional-params
    :initarg :positional-params
    :initform nil
    :accessor shell-positional-params)
   (script-name
    :initarg :script-name
    :initform "glish"
    :accessor shell-script-name)
   (aliases
    :initarg :aliases
    :initform (make-hash-table :test #'equal)
    :accessor shell-aliases)
   (functions
    :initarg :functions
    :initform (make-hash-table :test #'equal)
    :accessor shell-functions)
   (options
    :initarg :options
    :initform (list :errexit nil :nounset nil :pipefail nil :xtrace nil)
    :accessor shell-options)
   (exit-requested-p
    :initarg :exit-requested-p
    :initform nil
    :accessor shell-exit-requested-p)
   (exit-code
    :initarg :exit-code
    :initform 0
    :accessor shell-exit-code)
   (env-cache
    :initform nil
    :accessor shell-env-cache)))

(defmethod (setf shell-cwd) :after (val (state shell-state))
  (declare (ignore val))
  (setf (shell-env-cache state) nil))

(defun copy-string-hash-table (ht)
  (let ((copy (make-hash-table :test #'equal :size (max 16 (hash-table-count ht)))))
    (maphash (lambda (k v) (setf (gethash k copy) v)) ht)
    copy))

(defun sync-cwd-from-os (state)
  "Update STATE's cwd and PWD from the OS process working directory."
  (let ((dir (glish.posix:shell-getcwd)))
    (setf (shell-cwd state) dir)
    (setf (gethash "PWD" (shell-vars-table state)) dir)
    (setf (gethash "PWD" (shell-exported-table state)) t)
    (setf (shell-env-cache state) nil)
    dir))

(defun make-shell-state (&key (inherit-env t) (script-name "glish") positional-params)
  "Create a fresh SHELL-STATE, optionally populated from the current OS environment."
  (let ((state (make-instance 'shell-state
                              :script-name script-name
                              :positional-params (copy-list positional-params))))
    (when inherit-env
      (dolist (entry (glish.posix:shell-environ))
        (let ((eq-pos (position #\= entry)))
          (when (and eq-pos (> eq-pos 0))
            (let ((k (subseq entry 0 eq-pos))
                  (v (subseq entry (1+ eq-pos))))
              (setf (gethash k (shell-vars-table state)) v)
              (setf (gethash k (shell-exported-table state)) t))))))
    (sync-cwd-from-os state)
    state))

(defun clone-shell-state (state)
  "Deep-copy STATE for isolated subshell execution."
  (make-instance 'shell-state
                 :vars (copy-string-hash-table (shell-vars-table state))
                 :exported (copy-string-hash-table (shell-exported-table state))
                 :local-scopes (mapcar #'copy-string-hash-table (shell-local-scopes state))
                 :cwd (shell-cwd state)
                 :last-status (shell-last-status state)
                 :last-bg-pid (shell-last-bg-pid state)
                 :positional-params (copy-list (shell-positional-params state))
                 :script-name (shell-script-name state)
                 :aliases (copy-string-hash-table (shell-aliases state))
                 :functions (copy-string-hash-table (shell-functions state))
                 :options (copy-list (shell-options state))
                 :exit-requested-p nil
                 :exit-code 0))

;;; Variable lookup and scoping

(defun find-local-scope-for (state name)
  (dolist (frame (shell-local-scopes state) nil)
    (multiple-value-bind (val present-p) (gethash name frame)
      (declare (ignore val))
      (when present-p
        (return frame)))))

(defun shell-var (state name)
  "Return (values value present-p) for shell variable or special parameter NAME."
  (cond
    ((string= name "?") (values (princ-to-string (shell-last-status state)) t))
    ((string= name "$") (values (princ-to-string (glish.posix:get-pid)) t))
    ((string= name "!") (if (shell-last-bg-pid state)
                            (values (princ-to-string (shell-last-bg-pid state)) t)
                            (values "" nil)))
    ((string= name "#") (values (princ-to-string (length (shell-positional-params state))) t))
    ((string= name "0") (values (shell-script-name state) t))
    ((or (string= name "@") (string= name "*"))
     (let ((params (shell-positional-params state)))
       (if params
           (values (format nil "~{~A~^ ~}" params) t)
           (values "" nil))))
    ((and (> (length name) 0) (every #'digit-char-p name))
     (let ((idx (parse-integer name)))
       (if (and (> idx 0) (<= idx (length (shell-positional-params state))))
           (values (nth (1- idx) (shell-positional-params state)) t)
           (values nil nil))))
    ((string= name "PWD")
     (values (shell-cwd state) t))
    (t
     (let ((frame (find-local-scope-for state name)))
       (if frame
           (let ((val (gethash name frame)))
             (if (eq val +unset-sentinel+)
                 (values nil nil)
                 (values val t)))
           (gethash name (shell-vars-table state)))))))

(defun set-shell-var (state name value &key export-p)
  "Assign NAME to VALUE (coerced to string) in the nearest local scope or global table."
  (let ((str-val (if (stringp value) value (princ-to-string value)))
        (frame (find-local-scope-for state name)))
    (if frame
        (setf (gethash name frame) str-val)
        (setf (gethash name (shell-vars-table state)) str-val))
    (when export-p
      (setf (gethash name (shell-exported-table state)) t))
    (when (or export-p (gethash name (shell-exported-table state)))
      (setf (shell-env-cache state) nil))
    str-val))

(defun unset-shell-var (state name)
  "Unset variable NAME in the nearest local scope (shadowing) or global table."
  (let ((frame (find-local-scope-for state name)))
    (if frame
        (setf (gethash name frame) +unset-sentinel+)
        (progn
          (remhash name (shell-vars-table state))
          (remhash name (shell-exported-table state)))))
  (setf (shell-env-cache state) nil)
  t)

(defun export-shell-var (state name &optional (value nil value-supplied-p))
  "Mark NAME as exported, optionally setting its value."
  (when value-supplied-p
    (set-shell-var state name value))
  (setf (gethash name (shell-exported-table state)) t)
  (setf (shell-env-cache state) nil)
  t)

(defun local-shell-var (state name &optional (value nil value-supplied-p))
  "Declare NAME local in the innermost active function scope."
  (let ((frame (first (shell-local-scopes state))))
    (unless frame
      (error "local: can only be used inside a function"))
    (setf (gethash name frame)
          (if value-supplied-p
              (if (stringp value) value (princ-to-string value))
              +unset-sentinel+))
    t))

(defun push-local-scope (state)
  (push (make-hash-table :test #'equal) (shell-local-scopes state)))

(defun pop-local-scope (state)
  (pop (shell-local-scopes state)))

(defun exported-env-list (state &optional overrides)
  "Build a fresh list of \"KEY=VALUE\" strings for spawning child processes.
OVERRIDES is an optional alist of (NAME . VALUE) temporary command-prefix bindings."
  (cond
    ((and (null overrides) (null (shell-local-scopes state)))
     (let ((cached (shell-env-cache state)))
       (unless cached
         (let ((result nil))
           (maphash (lambda (k exported-p)
                      (when exported-p
                        (multiple-value-bind (v present-p) (shell-var state k)
                          (when present-p
                            (push (concatenate 'string k "=" v) result)))))
                    (shell-exported-table state))
           (setf cached result
                 (shell-env-cache state) result)))
       (copy-list cached)))
    ((null overrides)
     (let ((result nil))
       (maphash (lambda (k exported-p)
                  (when exported-p
                    (multiple-value-bind (v present-p) (shell-var state k)
                      (when present-p
                        (push (concatenate 'string k "=" v) result)))))
                (shell-exported-table state))
       result))
    (t
     (let ((merged (make-hash-table :test #'equal
                                    :size (+ (hash-table-count (shell-exported-table state))
                                             (length overrides) 8))))
       (maphash (lambda (k exported-p)
                  (when exported-p
                    (multiple-value-bind (v present-p) (shell-var state k)
                      (when present-p
                        (setf (gethash k merged) v)))))
                (shell-exported-table state))
       (dolist (pair overrides)
         (setf (gethash (car pair) merged)
               (if (stringp (cdr pair)) (cdr pair) (princ-to-string (cdr pair)))))
       (let ((result nil))
         (maphash (lambda (k v)
                    (push (concatenate 'string k "=" v) result))
                  merged)
         result)))))

;;; Aliases & Functions

(defun shell-alias (state name)
  (gethash name (shell-aliases state)))

(defun set-shell-alias (state name value)
  (setf (gethash name (shell-aliases state)) value))

(defun unset-shell-alias (state name)
  (remhash name (shell-aliases state)))

(defun shell-function (state name)
  (gethash name (shell-functions state)))

(defun set-shell-function (state name fn-node)
  (setf (gethash name (shell-functions state)) fn-node))

(defun unset-shell-function (state name)
  (remhash name (shell-functions state)))
