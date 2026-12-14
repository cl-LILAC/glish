;;;; main.lisp — CLI entrypoint (-c, script file, interactive pure-CL editor REPL) for glish

(in-package #:glish)

(defparameter +version+ "0.2.0")

(defun print-usage ()
  (format t "glish ~A — Generix LIsp SHell~%~%" +version+)
  (format t "Usage:~%")
  (format t "  glish                    Start interactive shell~%")
  (format t "  glish -c COMMAND [ARGS]  Execute COMMAND string~%")
  (format t "  glish SCRIPT [ARGS]      Execute script file~%")
  (format t "  glish --version          Show version~%")
  (format t "  glish --help             Show this help~%"))

(defun load-user-init-file ()
  "Load ~/.config/glish/init.lisp if it exists."
  (let* ((xdg (glish.posix:shell-getenv "XDG_CONFIG_HOME"))
         (home (glish.posix:shell-getenv "HOME"))
         (path (cond
                 ((and xdg (> (length xdg) 0))
                  (concatenate 'string (string-right-trim "/" xdg) "/glish/init.lisp"))
                 ((and home (> (length home) 0))
                  (concatenate 'string (string-right-trim "/" home) "/.config/glish/init.lisp"))
                 (t nil))))
    (when (and path (probe-file path))
      (handler-case
          (let ((*package* (find-package '#:glish-user)))
            (load path :verbose nil :print nil))
        (error (e)
          (format *error-output* "glish: warning: error loading ~A: ~A~%" path e))))))

(defun eval-lisp-repl-line (src state)
  "Evaluate SRC directly as Common Lisp in λ> REPL mode."
  (let ((trimmed (string-trim '(#\Space #\Tab #\Newline #\Return) src)))
    (when (zerop (length trimmed))
      (return-from eval-lisp-repl-line (glish.env:shell-last-status state)))
    (handler-case
        (let* ((glish.env:*shell* state)
               (val (glish.eval:eval-lisp-source (concatenate 'string "(progn " trimmed ")"))))
          (write-for-pipe val *standard-output*)
          (finish-output *standard-output*)
          (setf (glish.env:shell-last-status state) 0)
          0)
      (error (e)
        (format *error-output* "glish: lisp error: ~A~%" e)
        (setf (glish.env:shell-last-status state) 1)
        1))))

(defun run-interactive-repl (state)
  "Run the interactive TTY REPL with job control, shared history, and pure-CL multi-line editor."
  (glish.jobs:init-interactive-job-control 0)
  (setf glish.restarts:*interactive-restarts-p* t)
  (load-user-init-file)
  (let ((history (glish.history:load-history))
        (lisp-mode-p nil)
        (esc (code-char 27)))
    (setf glish.history::*active-history* history)
    (loop
      (glish.jobs:notify-completed-jobs *error-output*)
      (multiple-value-bind (src status new-lisp-mode-p)
          (glish.editor:read-interactive-line state history :lisp-mode-p lisp-mode-p)
        (setf lisp-mode-p new-lisp-mode-p)
        (case status
          (:eof
           (return (glish.env:shell-last-status state)))
          (:abort
           (setf (glish.env:shell-last-status state) 130))
          (:ok
           (let ((trimmed (string-trim '(#\Space #\Tab #\Newline #\Return) (or src ""))))
             (when (> (length trimmed) 0)
               (let* ((t0 (get-internal-real-time))
                      (rc
                        (handler-case
                            (if lisp-mode-p
                                (eval-lisp-repl-line src state)
                                (eval-string src state))
                          (glish.eval:shell-exit-signal (sig)
                            (return (glish.eval:shell-exit-signal-code sig)))
                          (glish.ast:glish-parse-error (e)
                            (format *error-output* "glish: parse error: ~A~%"
                                    (glish.ast:parse-error-message e))
                            2)
                          (error (e)
                            (format *error-output* "glish: error: ~A~%" e)
                            1)))
                      (dur-ms (truncate (* 1000 (- (get-internal-real-time) t0))
                                        internal-time-units-per-second)))
                 (setf glish.prompt:*last-command-duration-ms* dur-ms)
                 (when glish.editor:*emit-osc-p*
                   (ignore-errors
                     (glish.posix:fd-write-all-string
                      1 (format nil "~C]133;D;~D~C\\" esc rc esc))))
                 (glish.history:append-history history src
                                               :cwd (glish.env:shell-cwd state)
                                               :rc rc)
                 (when (glish.env:shell-exit-requested-p state)
                   (return (glish.env:shell-exit-code state))))))))))))

(defun run-noninteractive-stdin (state)
  "Line-oriented reader when stdin is piped/non-TTY."
  (let ((buf (make-string-output-stream)))
    (loop
      (let ((line (read-line *standard-input* nil :eof)))
        (when (eq line :eof)
          (return (glish.env:shell-last-status state)))
        (write-line line buf)
        (let ((src (get-output-stream-string buf)))
          (handler-case
              (progn
                (eval-string src state)
                (when (glish.env:shell-exit-requested-p state)
                  (return (glish.env:shell-exit-code state))))
            (glish.ast:incomplete-input-error ()
              (write-string src buf))
            (glish.eval:shell-exit-signal (sig)
              (return (glish.eval:shell-exit-signal-code sig)))
            (glish.ast:glish-parse-error (e)
              (format *error-output* "glish: parse error: ~A~%"
                      (glish.ast:parse-error-message e)))
            (error (e)
              (format *error-output* "glish: error: ~A~%" e))))))))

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
             (let ((state (glish.env:make-shell-state)))
               (if (glish.posix:isa-tty-p 0)
                   (run-interactive-repl state)
                   (run-noninteractive-stdin state))))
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
