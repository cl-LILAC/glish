;;;; posix-shim.lisp — SBCL sb-alien bindings to libglish_spawn.so

(in-package #:glish.posix)

(defvar *shim-loaded-p* nil)

;;; Signal constants (from sb-posix for architecture portability)
(defconstant +sighup+   sb-posix:sighup)
(defconstant +sigint+   sb-posix:sigint)
(defconstant +sigquit+  sb-posix:sigquit)
(defconstant +sigkill+  sb-posix:sigkill)
(defconstant +sigpipe+  sb-posix:sigpipe)
(defconstant +sigterm+  sb-posix:sigterm)
(defconstant +sigchld+  sb-posix:sigchld)
(defconstant +sigcont+  sb-posix:sigcont)
(defconstant +sigtstp+  sb-posix:sigtstp)
(defconstant +sigwinch+ sb-posix:sigwinch)

;;; Condition

(define-condition posix-error (error)
  ((errno   :initarg :errno   :reader posix-error-errno)
   (op      :initarg :op      :reader posix-error-op)
   (message :initarg :message :reader posix-error-message))
  (:report (lambda (c stream)
             (format stream "~A failed (errno ~D): ~A"
                     (posix-error-op c)
                     (posix-error-errno c)
                     (posix-error-message c)))))

;;; Foreign types

(sb-alien:define-alien-type glish-fd-action
    (sb-alien:struct glish-fd-action
                     (kind      sb-alien:int)
                     (fd        sb-alien:int)
                     (src-fd    sb-alien:int)
                     (open-kind sb-alien:int)
                     (raw-flags sb-alien:int)
                     (mode      sb-alien:int)
                     (path      sb-alien:c-string)))

(sb-alien:define-alien-type glish-wait-result-c
    (sb-alien:struct glish-wait-result-c
                     (pid  sb-alien:int)
                     (kind sb-alien:int)
                     (code sb-alien:int)))

(sb-alien:define-alien-routine ("glish_spawn_process" %glish-spawn-process) sb-alien:int
  (argv          (* sb-alien:system-area-pointer))
  (envp          (* sb-alien:system-area-pointer))
  (cwd           sb-alien:c-string)
  (pgid          sb-alien:int)
  (set-pgid      sb-alien:int)
  (search-path   sb-alien:int)
  (reset-signals sb-alien:int)
  (actions       (* glish-fd-action))
  (n-actions     sb-alien:int))

(sb-alien:define-alien-routine ("glish_waitpid" %glish-waitpid) sb-alien:int
  (pid        sb-alien:int)
  (wait-flags sb-alien:int)
  (out        (* glish-wait-result-c)))

(sb-alien:define-alien-routine ("glish_pipe" %glish-pipe) sb-alien:int
  (out-fds (* sb-alien:int))
  (cloexec sb-alien:int))

(sb-alien:define-alien-routine ("glish_open" %glish-open) sb-alien:int
  (path      sb-alien:c-string)
  (open-kind sb-alien:int)
  (raw-flags sb-alien:int)
  (mode      sb-alien:int))

(sb-alien:define-alien-routine ("glish_close" %glish-close) sb-alien:int
  (fd sb-alien:int))

(sb-alien:define-alien-routine ("glish_dup" %glish-dup) sb-alien:int
  (fd sb-alien:int))

(sb-alien:define-alien-routine ("glish_dup2" %glish-dup2) sb-alien:int
  (src-fd sb-alien:int)
  (dst-fd sb-alien:int))

(sb-alien:define-alien-routine ("glish_read" %glish-read) sb-alien:long
  (fd    sb-alien:int)
  (buf   sb-alien:system-area-pointer)
  (count sb-alien:unsigned-long))

(sb-alien:define-alien-routine ("glish_write" %glish-write) sb-alien:long
  (fd    sb-alien:int)
  (buf   sb-alien:system-area-pointer)
  (count sb-alien:unsigned-long))

(sb-alien:define-alien-routine ("glish_getpid" %glish-getpid) sb-alien:int)
(sb-alien:define-alien-routine ("glish_getpgrp" %glish-getpgrp) sb-alien:int)
(sb-alien:define-alien-routine ("glish_setpgid" %glish-setpgid) sb-alien:int
  (pid sb-alien:int) (pgid sb-alien:int))
(sb-alien:define-alien-routine ("glish_tcgetpgrp" %glish-tcgetpgrp) sb-alien:int
  (fd sb-alien:int))
(sb-alien:define-alien-routine ("glish_tcsetpgrp" %glish-tcsetpgrp) sb-alien:int
  (fd sb-alien:int) (pgid sb-alien:int))
(sb-alien:define-alien-routine ("glish_kill" %glish-kill) sb-alien:int
  (pid sb-alien:int) (sig sb-alien:int))
(sb-alien:define-alien-routine ("glish_isatty" %glish-isatty) sb-alien:int
  (fd sb-alien:int))
(sb-alien:define-alien-routine ("glish_tty_size" %glish-tty-size) sb-alien:int
  (fd sb-alien:int) (rows (* sb-alien:int)) (cols (* sb-alien:int)))
(sb-alien:define-alien-routine ("glish_tty_raw_enter" %glish-tty-raw-enter) sb-alien:int
  (fd sb-alien:int))
(sb-alien:define-alien-routine ("glish_tty_raw_leave" %glish-tty-raw-leave) sb-alien:int
  (fd sb-alien:int) (handle sb-alien:int))
(sb-alien:define-alien-routine ("glish_signals_init" %glish-signals-init) sb-alien:int)
(sb-alien:define-alien-routine ("glish_setup_interactive_signals" %glish-setup-interactive-signals) sb-alien:int)
(sb-alien:define-alien-routine ("glish_signal_fd" %glish-signal-fd) sb-alien:int)
(sb-alien:define-alien-routine ("glish_signal_drain" %glish-signal-drain) sb-alien:int
  (buf (* sb-alien:unsigned-char)) (max-bytes sb-alien:int))
(sb-alien:define-alien-routine ("glish_poll_fds" %glish-poll-fds) sb-alien:int
  (fd1 sb-alien:int) (fd2 sb-alien:int) (timeout-ms sb-alien:int))
(sb-alien:define-alien-routine ("glish_chdir" %glish-chdir) sb-alien:int
  (path sb-alien:c-string))
(sb-alien:define-alien-routine ("glish_getcwd" %glish-getcwd) sb-alien:int
  (buf (* sb-alien:char)) (buflen sb-alien:unsigned-long))
(sb-alien:define-alien-routine ("glish_getenv" %glish-getenv) sb-alien:c-string
  (name sb-alien:c-string))
(sb-alien:define-alien-routine ("glish_setenv" %glish-setenv) sb-alien:int
  (name sb-alien:c-string) (value sb-alien:c-string) (overwrite sb-alien:int))
(sb-alien:define-alien-routine ("glish_unsetenv" %glish-unsetenv) sb-alien:int
  (name sb-alien:c-string))
(sb-alien:define-alien-routine ("glish_environ_count" %glish-environ-count) sb-alien:int)
(sb-alien:define-alien-routine ("glish_environ_at" %glish-environ-at) sb-alien:c-string
  (index sb-alien:int))
(sb-alien:define-alien-routine ("glish_strerror" %glish-strerror) sb-alien:int
  (errnum sb-alien:int) (buf (* sb-alien:char)) (buflen sb-alien:unsigned-long))
(sb-alien:define-alien-routine ("glish_regex_match" %glish-regex-match) sb-alien:int
  (pattern sb-alien:c-string) (text sb-alien:c-string))

;;; Library loader

(defun candidate-shim-paths (&optional explicit-path)
  (let ((cands nil)
        (env-path (sb-ext:posix-getenv "GLISH_SHIM_PATH"))
        (exe-path (first sb-ext:*posix-argv*)))
    (when explicit-path (push explicit-path cands))
    (when (and env-path (> (length env-path) 0)) (push env-path cands))
    (when (and exe-path (> (length exe-path) 0) (char/= (char exe-path 0) #\-))
      (let* ((resolved (or (ignore-errors (truename exe-path)) (ignore-errors (pathname exe-path))))
             (dir (when resolved (make-pathname :name nil :type nil :defaults resolved)))
             (near (when dir (merge-pathnames "libglish_spawn.so" dir))))
        (when near
          (push (namestring near) cands))))
    ;; Also resolve via /proc/self/exe / *core-pathname* when login/sshd sets argv[0]="-glish"
    (let* ((self-exe (or (ignore-errors (truename "/proc/self/exe"))
                         (and (boundp 'sb-ext:*core-pathname*) sb-ext:*core-pathname*)))
           (dir (when self-exe (make-pathname :name nil :type nil :defaults self-exe)))
           (near (when dir (merge-pathnames "libglish_spawn.so" dir))))
      (when near
        (push (namestring near) cands)))
    (push (namestring (merge-pathnames "build/libglish_spawn.so" *default-pathname-defaults*)) cands)
    (push "build/libglish_spawn.so" cands)
    (push "/usr/local/lib/libglish_spawn.so" cands)
    (nreverse cands)))

(defun load-posix-shim (&optional path)
  "Idempotently load libglish_spawn.so."
  (when (and *shim-loaded-p* (null path))
    (return-from load-posix-shim t))
  (dolist (cand (candidate-shim-paths path))
    (let ((found (ignore-errors (probe-file cand))))
      (when found
        (sb-alien:load-shared-object (truename found) :dont-save t)
        (setf *shim-loaded-p* t)
        (return-from load-posix-shim t))))
  (error "Could not locate libglish_spawn.so (searched: ~{~A~^, ~})"
         (candidate-shim-paths path)))

(defun ensure-shim ()
  (unless *shim-loaded-p*
    (load-posix-shim)))

;;; Error formatting

(defun errno-string (errnum)
  (sb-alien:with-alien ((buf (sb-alien:array sb-alien:char 256)))
    (%glish-strerror errnum (sb-alien:cast buf (* sb-alien:char)) 256)
    (sb-alien:cast buf sb-alien:c-string)))

(defun check-rc (rc op)
  (if (< rc 0)
      (let ((err (- rc)))
        (error 'posix-error :errno err :op op :message (errno-string err)))
      rc))

;;; C string array allocation helpers (UTF-8, freed via unwind-protect)

(defun alloc-c-string (str)
  "Allocate a NUL-terminated UTF-8 foreign string; caller must free with sb-alien:free-alien."
  (let* ((octets (sb-ext:string-to-octets str :external-format :utf-8 :null-terminate t))
         (len (length octets))
         (mem (sb-alien:make-alien sb-alien:unsigned-char len))
         (sap (sb-alien:alien-sap mem)))
    (declare (type (simple-array (unsigned-byte 8) (*)) octets)
             (type fixnum len))
    (loop for i fixnum from 0 below len
          do (setf (sb-sys:sap-ref-8 sap i) (aref octets i)))
    mem))

(defun alloc-c-string-array (strings)
  "Allocate a NULL-terminated array of char* backed by ONE contiguous UTF-8 alien buffer.
Returns (values ptr-array byte-buffer); free both with FREE-C-STRING-ARRAY."
  (let* ((n (length strings))
         (encoded (make-array n))
         (total-bytes 0))
    (declare (type fixnum n total-bytes))
    (loop for s in strings
          for i fixnum from 0
          do (let ((octets (sb-ext:string-to-octets s :external-format :utf-8 :null-terminate t)))
               (setf (svref encoded i) octets)
               (incf total-bytes (length octets))))
    (let ((arr nil)
          (buf nil))
      (handler-case
          (progn
            (setf arr (sb-alien:make-alien sb-alien:system-area-pointer (1+ n)))
            (setf buf (sb-alien:make-alien sb-alien:unsigned-char (max 1 total-bytes)))
            (let ((base-sap (sb-alien:alien-sap buf))
                  (offset 0))
              (declare (type fixnum offset))
              (loop for i fixnum from 0 below n
                    do (let* ((octets (svref encoded i))
                              (olen (length octets)))
                         (declare (type (simple-array (unsigned-byte 8) (*)) octets)
                                  (type fixnum olen))
                         (setf (sb-alien:deref arr i) (sb-sys:sap+ base-sap offset))
                         (loop for j fixnum from 0 below olen
                               do (setf (sb-sys:sap-ref-8 base-sap (+ offset j))
                                        (aref octets j)))
                         (incf offset olen)))
              (setf (sb-alien:deref arr n) (sb-sys:int-sap 0)))
            (values arr buf))
        (error (e)
          (when buf (sb-alien:free-alien buf))
          (when arr (sb-alien:free-alien arr))
          (error e))))))

(defun free-c-string-array (arr buf)
  (when buf (sb-alien:free-alien buf))
  (when arr (sb-alien:free-alien arr)))

;;; Open flag decoding

(defun decode-open-flags (flags)
  "Return (values open-kind raw-flags)."
  (cond
    ((integerp flags) (values 4 flags))
    ((eq flags :read) (values 0 0))
    ((eq flags :write-trunc) (values 1 0))
    ((eq flags :write-append) (values 2 0))
    ((eq flags :rdwr) (values 3 0))
    (t (error "Unknown open flags specifier: ~S" flags))))

;;; Process spawning & wait

(defstruct wait-result
  (pid  0     :type integer)
  (kind :none :type keyword)
  (code 0     :type integer))

(defun spawn-process (argv &key env cwd (pgid 0) set-pgid-p fd-actions
                             (search-path-p t) (reset-signals-p t))
  "Spawn an external process via posix_spawn/posix_spawnp without forking SBCL."
  (ensure-shim)
  (let* ((argv-list (coerce argv 'list))
         (env-list (when env (coerce env 'list)))
         (n-act (length fd-actions))
         (argv-arr nil) (argv-buf nil)
         (env-arr nil)  (env-buf nil)
         (act-arr nil)  (act-strs nil))
    (unwind-protect
         (progn
           (multiple-value-setq (argv-arr argv-buf) (alloc-c-string-array argv-list))
           (when env-list
             (multiple-value-setq (env-arr env-buf) (alloc-c-string-array env-list)))
           (when (> n-act 0)
             (setf act-arr (sb-alien:make-alien glish-fd-action n-act))
             (loop for act in fd-actions
                   for i from 0
                   do (let ((slot (sb-alien:deref act-arr i)))
                        (ecase (first act)
                          (:dup2
                           (setf (sb-alien:slot slot 'kind) 1
                                 (sb-alien:slot slot 'src-fd) (second act)
                                 (sb-alien:slot slot 'fd) (third act)
                                 (sb-alien:slot slot 'open-kind) 0
                                 (sb-alien:slot slot 'raw-flags) 0
                                 (sb-alien:slot slot 'mode) 0
                                 (sb-alien:slot slot 'path) nil))
                          (:close
                           (setf (sb-alien:slot slot 'kind) 2
                                 (sb-alien:slot slot 'fd) (second act)
                                 (sb-alien:slot slot 'src-fd) 0
                                 (sb-alien:slot slot 'open-kind) 0
                                 (sb-alien:slot slot 'raw-flags) 0
                                 (sb-alien:slot slot 'mode) 0
                                 (sb-alien:slot slot 'path) nil))
                          (:open
                           (destructuring-bind (dst path flags &optional (mode #o666)) (rest act)
                             (multiple-value-bind (okind rflags) (decode-open-flags flags)
                               (let ((cpath (alloc-c-string path)))
                                 (push cpath act-strs)
                                 (setf (sb-alien:slot slot 'kind) 3
                                       (sb-alien:slot slot 'fd) dst
                                       (sb-alien:slot slot 'src-fd) 0
                                       (sb-alien:slot slot 'open-kind) okind
                                       (sb-alien:slot slot 'raw-flags) rflags
                                       (sb-alien:slot slot 'mode) mode
                                       (sb-alien:slot slot 'path)
                                       (sb-alien:cast cpath sb-alien:c-string))))))))))
           (let ((rc (%glish-spawn-process
                      argv-arr
                      (or env-arr (sb-alien:sap-alien (sb-sys:int-sap 0) (* sb-alien:system-area-pointer)))
                      cwd
                      pgid
                      (if set-pgid-p 1 0)
                      (if search-path-p 1 0)
                      (if reset-signals-p 1 0)
                      (or act-arr (sb-alien:sap-alien (sb-sys:int-sap 0) (* glish-fd-action)))
                      n-act)))
             (check-rc rc "posix_spawn")))
      (free-c-string-array argv-arr argv-buf)
      (free-c-string-array env-arr env-buf)
      (dolist (c act-strs) (sb-alien:free-alien c))
      (when act-arr (sb-alien:free-alien act-arr)))))

(defun wait-pid (pid &key nohang-p untraced-p continued-p)
  "Wait for PID and return a WAIT-RESULT struct."
  (ensure-shim)
  (let ((flags (logior (if nohang-p 1 0)
                       (if untraced-p 2 0)
                       (if continued-p 4 0))))
    (sb-alien:with-alien ((res glish-wait-result-c))
      (check-rc (%glish-waitpid pid flags (sb-alien:addr res)) "waitpid")
      (let ((k (case (sb-alien:slot res 'kind)
                 (1 :exited)
                 (2 :signaled)
                 (3 :stopped)
                 (4 :continued)
                 (otherwise :none))))
        (make-wait-result :pid (sb-alien:slot res 'pid)
                          :kind k
                          :code (sb-alien:slot res 'code))))))

;;; Pipes & file descriptors

(defun make-pipe (&key (cloexec-p t))
  "Create a pipe, returning (values read-fd write-fd)."
  (ensure-shim)
  (sb-alien:with-alien ((fds (sb-alien:array sb-alien:int 2)))
    (check-rc (%glish-pipe (sb-alien:cast fds (* sb-alien:int)) (if cloexec-p 1 0)) "pipe2")
    (values (sb-alien:deref fds 0) (sb-alien:deref fds 1))))

(defun fd-open (path flags &optional (mode #o666))
  (ensure-shim)
  (multiple-value-bind (okind rflags) (decode-open-flags flags)
    (check-rc (%glish-open path okind rflags mode) "open")))

(defun fd-close (fd)
  (ensure-shim)
  (check-rc (%glish-close fd) "close")
  t)

(defun fd-dup (fd)
  (ensure-shim)
  (check-rc (%glish-dup fd) "dup"))

(defun fd-dup2 (src dst)
  (ensure-shim)
  (check-rc (%glish-dup2 src dst) "dup2"))

(defun fd-read-bytes (fd &optional (max-bytes 4096))
  "Read up to MAX-BYTES from FD, returning a (simple-array (unsigned-byte 8) (*))."
  (ensure-shim)
  (let ((buf (make-array max-bytes :element-type '(unsigned-byte 8))))
    (let ((n (sb-sys:with-pinned-objects (buf)
               (%glish-read fd (sb-sys:vector-sap buf) max-bytes))))
      (check-rc n "read")
      (if (= n max-bytes)
          buf
          (subseq buf 0 n)))))

(defun fd-write-bytes (fd octets &key (start 0) end)
  "Write OCTETS[START..END] to FD, returning number of bytes written."
  (ensure-shim)
  (let* ((vec (if (typep octets '(simple-array (unsigned-byte 8) (*)))
                  octets
                  (coerce octets '(simple-array (unsigned-byte 8) (*)))))
         (stop (or end (length vec)))
         (count (- stop start)))
    (when (<= count 0)
      (return-from fd-write-bytes 0))
    (let ((n (sb-sys:with-pinned-objects (vec)
               (%glish-write fd (sb-sys:sap+ (sb-sys:vector-sap vec) start) count))))
      (check-rc n "write"))))

(defun fd-read-all-string (fd)
  "Read FD until EOF and decode as UTF-8 string."
  (let ((chunks nil)
        (total 0))
    (loop
      (let ((chunk (fd-read-bytes fd 4096)))
        (when (zerop (length chunk))
          (return))
        (incf total (length chunk))
        (push chunk chunks)))
    (let ((all (make-array total :element-type '(unsigned-byte 8)))
          (pos 0))
      (dolist (c (nreverse chunks))
        (replace all c :start1 pos)
        (incf pos (length c)))
      (sb-ext:octets-to-string all :external-format :utf-8))))

(defun fd-write-all-string (fd string)
  "Encode STRING as UTF-8 and write all bytes to FD."
  (let* ((octets (sb-ext:string-to-octets string :external-format :utf-8))
         (total (length octets))
         (written 0))
    (loop while (< written total)
          do (let ((n (fd-write-bytes fd octets :start written :end total)))
               (when (zerop n)
                 (return))
               (incf written n)))
    written))

;;; Process groups, signals & TTY

(defun get-pid ()
  (ensure-shim)
  (%glish-getpid))

(defun get-pgrp ()
  (ensure-shim)
  (%glish-getpgrp))

(defun set-pgid (pid pgid)
  (ensure-shim)
  (check-rc (%glish-setpgid pid pgid) "setpgid")
  t)

(defun tc-get-pgrp (fd)
  (ensure-shim)
  (check-rc (%glish-tcgetpgrp fd) "tcgetpgrp"))

(defun tc-set-pgrp (fd pgid)
  (ensure-shim)
  (check-rc (%glish-tcsetpgrp fd pgid) "tcsetpgrp")
  t)

(defun send-signal (pid sig)
  (ensure-shim)
  (check-rc (%glish-kill pid sig) "kill")
  t)

(defun isa-tty-p (fd)
  (ensure-shim)
  (not (zerop (%glish-isatty fd))))

(defun tty-size (fd)
  "Return (values rows cols) for TTY FD."
  (ensure-shim)
  (sb-alien:with-alien ((rows sb-alien:int)
                        (cols sb-alien:int))
    (check-rc (%glish-tty-size fd (sb-alien:addr rows) (sb-alien:addr cols)) "ioctl(TIOCGWINSZ)")
    (values rows cols)))

(defun tty-raw-enter (fd)
  (ensure-shim)
  (check-rc (%glish-tty-raw-enter fd) "tty_raw_enter"))

(defun tty-raw-leave (fd handle)
  (ensure-shim)
  (check-rc (%glish-tty-raw-leave fd handle) "tty_raw_leave")
  t)

(defun signals-init ()
  (ensure-shim)
  (check-rc (%glish-signals-init) "signals_init"))

(defun setup-interactive-signals ()
  (ensure-shim)
  (check-rc (%glish-setup-interactive-signals) "setup_interactive_signals"))

(defun signal-fd ()
  (ensure-shim)
  (%glish-signal-fd))

(defun poll-fds (fd1 fd2 &optional (timeout-ms -1))
  "Poll up to two FDs (pass -1 to skip an FD). Returns bitmask: bit 0 = fd1 ready, bit 1 = fd2 ready."
  (ensure-shim)
  (check-rc (%glish-poll-fds (or fd1 -1) (or fd2 -1) timeout-ms) "poll"))

(defun signal-drain ()
  "Drain queued signal tags from the async-signal-safe self-pipe as keywords."
  (ensure-shim)
  (sb-alien:with-alien ((buf (sb-alien:array sb-alien:unsigned-char 64)))
    (let ((n (check-rc (%glish-signal-drain (sb-alien:cast buf (* sb-alien:unsigned-char)) 64)
                       "signal_drain"))
          (out nil))
      (loop for i from 0 below n
            do (let ((tag (sb-alien:deref buf i)))
                 (case tag
                   (1 (push :sigchld out))
                   (2 (push :sigwinch out))
                   (3 (push :sigint out))
                   (4 (push :sigtstp out))
                   (5 (push :sigterm out)))))
      (nreverse out))))

;;; Working directory & environment

(defun shell-chdir (path)
  (ensure-shim)
  (check-rc (%glish-chdir path) "chdir")
  t)

(defun shell-getcwd ()
  (ensure-shim)
  (sb-alien:with-alien ((buf (sb-alien:array sb-alien:char 4096)))
    (check-rc (%glish-getcwd (sb-alien:cast buf (* sb-alien:char)) 4096) "getcwd")
    (sb-alien:cast buf sb-alien:c-string)))

(defun shell-getenv (name)
  (ensure-shim)
  (%glish-getenv name))

(defun shell-setenv (name value)
  (ensure-shim)
  (check-rc (%glish-setenv name value 1) "setenv")
  t)

(defun shell-unsetenv (name)
  (ensure-shim)
  (check-rc (%glish-unsetenv name) "unsetenv")
  t)

(defun shell-environ ()
  (ensure-shim)
  (let ((n (%glish-environ-count)))
    (loop for i from 0 below n
          for entry = (%glish-environ-at i)
          when entry collect entry)))

(defun regex-match-p (pattern text)
  "Match POSIX Extended Regular Expression PATTERN against TEXT. Returns T, NIL, or signals error on invalid regex."
  (ensure-shim)
  (let ((rc (%glish-regex-match pattern text)))
    (cond
      ((= rc 1) t)
      ((= rc 0) nil)
      (t (error "Invalid regular expression: ~S" pattern)))))
