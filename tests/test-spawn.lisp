;;;; test-spawn.lisp — Tests for libglish_spawn.so and glish.posix

(in-package #:cl-user)

(unless (find-package '#:glish.posix)
  (require :sb-posix)
  (load (merge-pathnames "../lisp/package.lisp" *load-truename*))
  (load (merge-pathnames "../lisp/posix-shim.lisp" *load-truename*)))

(defpackage #:glish.test-spawn
  (:use #:cl #:glish.posix)
  (:export #:run-spawn-tests))

(in-package #:glish.test-spawn)

(defvar *pass-count* 0)
(defvar *fail-count* 0)

(defmacro check (name form)
  `(handler-case
       (if ,form
           (incf *pass-count*)
           (progn
             (incf *fail-count*)
             (format *error-output* "  FAIL: ~A~%" ,name)))
     (error (e)
       (incf *fail-count*)
       (format *error-output* "  ERROR in ~A: ~A~%" ,name e))))

(defun run-spawn-tests ()
  (setf *pass-count* 0 *fail-count* 0)
  (load-posix-shim)
  (format t "~&=== glish POSIX Shim Tests ===~%")

  ;; 1. Basic spawn + pipe capture
  (multiple-value-bind (rfd wfd) (make-pipe :cloexec-p t)
    (let ((pid (spawn-process (list "/bin/echo" "hello" "glish")
                              :fd-actions (list (list :dup2 wfd 1))
                              :search-path-p nil)))
      (fd-close wfd)
      (let ((out (fd-read-all-string rfd))
            (wr (wait-pid pid)))
        (fd-close rfd)
        (check "echo exit status 0" (and (eq (wait-result-kind wr) :exited)
                                         (= (wait-result-code wr) 0)))
        (check "echo output captured" (string= out (format nil "hello glish~%"))))))

  ;; 2. PATH search + custom env + cwd
  (multiple-value-bind (rfd wfd) (make-pipe :cloexec-p t)
    (let ((pid (spawn-process (list "sh" "-c" "printf '%s|%s' \"$GLISH_TEST_VAR\" \"$PWD\"")
                              :env (list "PATH=/usr/bin:/bin" "GLISH_TEST_VAR=ok42")
                              :cwd "/tmp"
                              :fd-actions (list (list :dup2 wfd 1))
                              :search-path-p t)))
      (fd-close wfd)
      (let ((out (fd-read-all-string rfd))
            (wr (wait-pid pid)))
        (fd-close rfd)
        (check "env + cwd override exit 0" (= (wait-result-code wr) 0))
        (check "env + cwd override output" (string= out "ok42|/tmp")))))

  ;; 3. Nonexistent binary signals posix-error
  (check "nonexistent binary signals posix-error"
         (handler-case
             (progn
               (spawn-process (list "/nonexistent/glish-does-not-exist") :search-path-p nil)
               nil)
           (posix-error (e) (= (posix-error-errno e) 2))))

  ;; 4. Two-stage external pipeline via OS pipe2
  (multiple-value-bind (p1-r p1-w) (make-pipe :cloexec-p t)
    (multiple-value-bind (p2-r p2-w) (make-pipe :cloexec-p t)
      (let ((pid1 (spawn-process (list "/bin/sh" "-c" "printf 'b\\na\\nc\\n'")
                                 :fd-actions (list (list :dup2 p1-w 1))
                                 :search-path-p nil))
            (pid2 (spawn-process (list "/usr/bin/sort")
                                 :fd-actions (list (list :dup2 p1-r 0)
                                                   (list :dup2 p2-w 1))
                                 :search-path-p nil)))
        (fd-close p1-r)
        (fd-close p1-w)
        (fd-close p2-w)
        (let ((out (fd-read-all-string p2-r))
              (w1 (wait-pid pid1))
              (w2 (wait-pid pid2)))
          (fd-close p2-r)
          (check "2-stage pipe exit codes" (and (= (wait-result-code w1) 0)
                                                (= (wait-result-code w2) 0)))
          (check "2-stage pipe sorted output" (string= out (format nil "a~%b~%c~%")))))))

  ;; 5. File redirection via :open (:write-trunc, :write-append, :read)
  (let ((tmp (format nil "/tmp/glish-shim-redir-~D.txt" (get-pid))))
    (unwind-protect
         (progn
           (let ((p1 (spawn-process (list "/bin/echo" "first")
                                    :fd-actions (list (list :open 1 tmp :write-trunc #o644))
                                    :search-path-p nil)))
             (wait-pid p1))
           (let ((p2 (spawn-process (list "/bin/echo" "second")
                                    :fd-actions (list (list :open 1 tmp :write-append #o644))
                                    :search-path-p nil)))
             (wait-pid p2))
           (let ((fd (fd-open tmp :read)))
             (unwind-protect
                  (check "file open trunc + append + read"
                         (string= (fd-read-all-string fd) (format nil "first~%second~%")))
               (fd-close fd))))
      (ignore-errors (delete-file tmp))))

  ;; 6. Non-zero exit code & signal termination
  (let ((pid (spawn-process (list "/bin/sh" "-c" "exit 7") :search-path-p nil)))
    (let ((wr (wait-pid pid)))
      (check "non-zero exit code 7"
             (and (eq (wait-result-kind wr) :exited)
                  (= (wait-result-code wr) 7)))))

  (let ((pid (spawn-process (list "/bin/sleep" "10") :search-path-p nil)))
    (send-signal pid +sigkill+)
    (let ((wr (wait-pid pid)))
      (check "signaled process reports :signaled SIGKILL"
             (and (eq (wait-result-kind wr) :signaled)
                  (= (wait-result-code wr) +sigkill+)))))

  ;; 7. Signals self-pipe init & drain (receives SIGCHLD)
  (let ((sfd (signals-init)))
    (check "signals-init returns valid fd" (>= sfd 0))
    (signal-drain)
    (let ((pid (spawn-process (list "/bin/true") :search-path-p nil)))
      (wait-pid pid)
      (let ((sigs (signal-drain)))
        (check "self-pipe receives :sigchld" (member :sigchld sigs)))))

  (format t "Spawn tests: ~D passed, ~D failed~%" *pass-count* *fail-count*)
  (zerop *fail-count*))

(unless (member :glish-running-master-suite *features*)
  (unless (run-spawn-tests)
    (sb-ext:exit :code 1)))
