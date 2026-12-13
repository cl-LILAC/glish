;;;; main.lisp — CLI entrypoint (-c, script file, basic REPL) for glish

(in-package #:glish)

(defparameter +version+ "0.1.0")

(defun print-usage ()
  (format t "glish ~A — Generix LIsp SHell~%~%" +version+)
  (format t "Usage:~%")
  (format t "  glish                    Start interactive shell~%")
  (format t "  glish -c COMMAND [ARGS]  Execute COMMAND string~%")
  (format t "  glish SCRIPT [ARGS]      Execute script file~%")
  (format t "  glish --version          Show version~%")
  (format t "  glish --help             Show this help~%"))

(defun run-basic-repl (state)
  "Milestone 0/1 line-oriented REPL (replaced by pure-CL line editor in Milestone 2)."
  (let ((buf (make-string-output-stream))
        (continuing-p nil)
        (interactive-p (glish.posix:isa-tty-p 0)))
    (loop
      (when interactive-p
        (format t "~A" (if continuing-p "...> " "glish> "))
        (finish-output))
      (let ((line (read-line *standard-input* nil :eof)))
        (when (eq line :eof)
          (when interactive-p (terpri))
          (return (glish.env:shell-last-status state)))
        (write-line line buf)
        (let ((src (get-output-stream-string buf)))
          (handler-case
              (progn
                (eval-string src state)
                (setf continuing-p nil)
                (when (glish.env:shell-exit-requested-p state)
                  (return (glish.env:shell-exit-code state))))
            (glish.ast:incomplete-input-error ()
              (write-string src buf)
              (setf continuing-p t))
            (glish.eval:shell-exit-signal (sig)
              (return (glish.eval:shell-exit-signal-code sig)))
            (glish.ast:glish-parse-error (e)
              (format *error-output* "glish: parse error: ~A~%"
                      (glish.ast:parse-error-message e))
              (setf continuing-p nil))
            (error (e)
              (format *error-output* "glish: error: ~A~%" e)
              (setf continuing-p nil))))))))

(defun run-script-file (path args)
  (let* ((state (glish.env:make-shell-state :script-name path :positional-params args))
         (content (with-open-file (in path :direction :input :external-format :utf-8)
                    (let ((s (make-string (file-length in))))
                      (subseq s 0 (read-sequence s in))))))
    (handler-case
        (eval-string content state)
      (glish.eval:shell-exit-signal (sig)
        (glish.eval:shell-exit-signal-code sig))
      (glish.ast:glish-parse-error (e)
        (format *error-output* "glish: ~A: ~A~%" path (glish.ast:parse-error-message e))
        2))))

(defun glish-main (&optional (argv (rest sb-ext:*posix-argv*)))
  "Standalone CLI entrypoint for glish."
  (glish.posix:load-posix-shim)
  (let ((exit-code
          (cond
            ((null argv)
             (run-basic-repl (glish.env:make-shell-state)))
            ((or (string= (first argv) "-h") (string= (first argv) "--help"))
             (print-usage)
             0)
            ((or (string= (first argv) "-v") (string= (first argv) "--version"))
             (format t "glish ~A (SBCL ~A)~%" +version+ (lisp-implementation-version))
             0)
            ((string= (first argv) "-c")
             (if (null (second argv))
                 (progn
                   (format *error-output* "glish: -c: option requires an argument~%")
                   2)
                 (let* ((cmd (second argv))
                        (script-name (or (third argv) "glish"))
                        (params (cdddr argv))
                        (state (glish.env:make-shell-state
                                :script-name script-name
                                :positional-params params)))
                   (handler-case
                       (eval-string cmd state)
                     (glish.eval:shell-exit-signal (sig)
                       (glish.eval:shell-exit-signal-code sig))
                     (glish.ast:glish-parse-error (e)
                       (format *error-output* "glish: parse error: ~A~%"
                               (glish.ast:parse-error-message e))
                       2)))))
            (t
             (run-script-file (first argv) (rest argv))))))
    (sb-ext:exit :code (if (integerp exit-code) exit-code 0))))
