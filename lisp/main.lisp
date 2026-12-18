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
      (multiple-value-bind (src status new-lisp-mode-p cached-ast ast-cached-p)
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
                            (cond
                              (lisp-mode-p
                               (eval-lisp-repl-line src state))
                              (ast-cached-p
                               (if cached-ast
                                   (eval-ast cached-ast state)
                                   (glish.env:shell-last-status state)))
                              (t
                               (eval-string src state)))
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

(defconstant +stdin-lambda-char+ (code-char #x03BB))

(defstruct stdin-scan-state
  (in-sq              nil)
  (in-ansi-sq         nil)
  (in-dq              nil)
  (paren-depth        0   :type fixnum)
  (lisp-depth         0   :type fixnum)
  (lisp-block-comment 0   :type fixnum)
  (in-lisp-str        nil)
  (in-lisp-bar        nil)
  (heredocs           nil :type list)
  (trailing-bs        nil))

(defun reset-stdin-scan-state (st)
  (setf (stdin-scan-state-in-sq st) nil
        (stdin-scan-state-in-ansi-sq st) nil
        (stdin-scan-state-in-dq st) nil
        (stdin-scan-state-paren-depth st) 0
        (stdin-scan-state-lisp-depth st) 0
        (stdin-scan-state-lisp-block-comment st) 0
        (stdin-scan-state-in-lisp-str st) nil
        (stdin-scan-state-in-lisp-bar st) nil
        (stdin-scan-state-heredocs st) nil
        (stdin-scan-state-trailing-bs st) nil)
  st)

(defun stdin-scan-balanced-p (st)
  "Return T when ST has no obviously unclosed quotes, parens, Lisp forms, heredocs, or line continuations."
  (and (not (stdin-scan-state-in-sq st))
       (not (stdin-scan-state-in-ansi-sq st))
       (not (stdin-scan-state-in-dq st))
       (zerop (stdin-scan-state-paren-depth st))
       (zerop (stdin-scan-state-lisp-depth st))
       (zerop (stdin-scan-state-lisp-block-comment st))
       (not (stdin-scan-state-in-lisp-str st))
       (not (stdin-scan-state-in-lisp-bar st))
       (null (stdin-scan-state-heredocs st))
       (not (stdin-scan-state-trailing-bs st))))

(defun lisp-trigger-advance (line i len)
  "If LINE at I starts ,(, λ(, ,@(, or λ@(, return index after '('; else NIL."
  (let ((c (char line i)))
    (when (or (char= c #\,) (char= c +stdin-lambda-char+))
      (cond
        ((and (< (1+ i) len) (char= (char line (1+ i)) #\())
         (+ i 2))
        ((and (< (+ i 2) len)
              (char= (char line (1+ i)) #\@)
              (char= (char line (+ i 2)) #\())
         (+ i 3))
        (t nil)))))

(defun parse-heredoc-delim-at (line start len)
  "Parse heredoc delimiter starting just after '<<' at START.
Returns (values delim-or-nil strip-tabs-p next-index)."
  (let ((j start)
        (strip-tabs-p nil))
    (when (and (< j len) (char= (char line j) #\-))
      (setf strip-tabs-p t)
      (incf j))
    (loop while (and (< j len) (member (char line j) '(#\Space #\Tab)))
          do (incf j))
    (let ((out (make-string-output-stream)))
      (loop while (< j len)
            do (let ((c (char line j)))
                 (cond
                   ((member c '(#\Space #\Tab #\; #\| #\& #\( #\) #\< #\> #\#))
                    (return))
                   ((char= c #\')
                    (incf j)
                    (loop while (and (< j len) (char/= (char line j) #\'))
                          do (write-char (char line j) out) (incf j))
                    (when (< j len) (incf j)))
                   ((char= c #\")
                    (incf j)
                    (loop while (and (< j len) (char/= (char line j) #\"))
                          do (write-char (char line j) out) (incf j))
                    (when (< j len) (incf j)))
                   ((and (char= c #\\) (< (1+ j) len))
                    (incf j)
                    (write-char (char line j) out)
                    (incf j))
                   (t
                    (write-char c out)
                    (incf j)))))
      (let ((delim (get-output-stream-string out)))
        (values (when (> (length delim) 0) delim) strip-tabs-p j)))))

(defun scan-stdin-line (st line)
  "Incrementally update STDIN-SCAN-STATE ST by scanning only the newly read LINE in O(length LINE)."
  ;; Active heredoc body consumes raw lines until delimiter matches
  (when (stdin-scan-state-heredocs st)
    (let* ((front (first (stdin-scan-state-heredocs st)))
           (delim (car front))
           (strip-tabs-p (cdr front))
           (cand (if strip-tabs-p (string-left-trim '(#\Tab) line) line)))
      (when (string= cand delim)
        (pop (stdin-scan-state-heredocs st))))
    (return-from scan-stdin-line st))
  (setf (stdin-scan-state-trailing-bs st) nil)
  (let ((i 0)
        (len (length line))
        (word-start-p t))
    (declare (type fixnum i len))
    (loop while (< i len)
          do (let ((c (char line i)))
               (cond
                 ;; Inside quasiquote Lisp expression
                 ((> (stdin-scan-state-lisp-depth st) 0)
                  (cond
                    ((> (stdin-scan-state-lisp-block-comment st) 0)
                     (cond
                       ((and (char= c #\#) (< (1+ i) len) (char= (char line (1+ i)) #\|))
                        (incf (stdin-scan-state-lisp-block-comment st))
                        (incf i 2))
                       ((and (char= c #\|) (< (1+ i) len) (char= (char line (1+ i)) #\#))
                        (decf (stdin-scan-state-lisp-block-comment st))
                        (incf i 2))
                       (t (incf i))))
                    ((stdin-scan-state-in-lisp-str st)
                     (cond
                       ((char= c #\\) (incf i (if (< (1+ i) len) 2 1)))
                       ((char= c #\") (setf (stdin-scan-state-in-lisp-str st) nil) (incf i))
                       (t (incf i))))
                    ((stdin-scan-state-in-lisp-bar st)
                     (cond
                       ((char= c #\\) (incf i (if (< (1+ i) len) 2 1)))
                       ((char= c #\|) (setf (stdin-scan-state-in-lisp-bar st) nil) (incf i))
                       (t (incf i))))
                    (t
                     (cond
                       ((char= c #\;) (return))
                       ((char= c #\") (setf (stdin-scan-state-in-lisp-str st) t) (incf i))
                       ((char= c #\|) (setf (stdin-scan-state-in-lisp-bar st) t) (incf i))
                       ((and (char= c #\#) (< (1+ i) len) (char= (char line (1+ i)) #\|))
                        (incf (stdin-scan-state-lisp-block-comment st))
                        (incf i 2))
                       ((and (char= c #\#) (< (1+ i) len) (char= (char line (1+ i)) #\\))
                        (incf i (min (- len i) 3)))
                       ((char= c #\() (incf (stdin-scan-state-lisp-depth st)) (incf i))
                       ((char= c #\)) (decf (stdin-scan-state-lisp-depth st)) (incf i))
                       (t (incf i))))))
                 ;; Single-quoted string
                 ((stdin-scan-state-in-sq st)
                  (when (char= c #\')
                    (setf (stdin-scan-state-in-sq st) nil))
                  (incf i))
                 ;; $'...' ANSI-C quoted string
                 ((stdin-scan-state-in-ansi-sq st)
                  (cond
                    ((char= c #\\) (incf i (if (< (1+ i) len) 2 1)))
                    ((char= c #\') (setf (stdin-scan-state-in-ansi-sq st) nil) (incf i))
                    (t (incf i))))
                 ;; Double-quoted string (supports nested ,(...) / λ(...))
                 ((stdin-scan-state-in-dq st)
                  (let ((next-lisp (lisp-trigger-advance line i len)))
                    (cond
                      ((char= c #\\)
                       (if (< (1+ i) len)
                           (incf i 2)
                           (progn (setf (stdin-scan-state-trailing-bs st) t) (incf i))))
                      ((char= c #\") (setf (stdin-scan-state-in-dq st) nil) (incf i))
                      (next-lisp
                       (setf (stdin-scan-state-lisp-depth st) 1
                             i next-lisp))
                      (t (incf i)))))
                 ;; Normal shell mode
                 (t
                  (let ((next-lisp (lisp-trigger-advance line i len)))
                    (cond
                      ((member c '(#\Space #\Tab #\Return))
                       (setf word-start-p t)
                       (incf i))
                      ((and word-start-p (char= c #\#))
                       (return))
                      ((char= c #\\)
                       (if (< (1+ i) len)
                           (progn (setf word-start-p nil) (incf i 2))
                           (progn (setf (stdin-scan-state-trailing-bs st) t) (incf i))))
                      ((and (char= c #\$) (< (1+ i) len) (char= (char line (1+ i)) #\'))
                       (setf (stdin-scan-state-in-ansi-sq st) t
                             word-start-p nil)
                       (incf i 2))
                      ((char= c #\')
                       (setf (stdin-scan-state-in-sq st) t
                             word-start-p nil)
                       (incf i))
                      ((char= c #\")
                       (setf (stdin-scan-state-in-dq st) t
                             word-start-p nil)
                       (incf i))
                      (next-lisp
                       (setf (stdin-scan-state-lisp-depth st) 1
                             word-start-p nil
                             i next-lisp))
                      ((char= c #\()
                       (incf (stdin-scan-state-paren-depth st))
                       (setf word-start-p t)
                       (incf i))
                      ((char= c #\))
                       (when (> (stdin-scan-state-paren-depth st) 0)
                         (decf (stdin-scan-state-paren-depth st)))
                       (setf word-start-p t)
                       (incf i))
                      ((and (char= c #\<)
                            (< (1+ i) len)
                            (char= (char line (1+ i)) #\<)
                            (not (and (< (+ i 2) len) (char= (char line (+ i 2)) #\<)))
                            (zerop (stdin-scan-state-paren-depth st)))
                       (multiple-value-bind (delim strip-p next-j)
                           (parse-heredoc-delim-at line (+ i 2) len)
                         (when delim
                           (setf (stdin-scan-state-heredocs st)
                                 (nconc (stdin-scan-state-heredocs st)
                                        (list (cons delim strip-p)))))
                         (setf word-start-p nil
                               i next-j)))
                      ((member c '(#\; #\| #\&))
                       (setf word-start-p t)
                       (incf i))
                      (t
                       (setf word-start-p nil)
                       (incf i)))))))))
  st)

(defun join-accumulated-lines (rev-lines)
  "Join reversed list of lines with trailing newlines in a single O(total-chars) pass."
  (let* ((ordered (reverse rev-lines))
         (total (loop for l in ordered sum (1+ (length l))))
         (out (make-string total))
         (pos 0))
    (declare (type fixnum total pos))
    (dolist (l ordered out)
      (let ((llen (length l)))
        (replace out l :start1 pos)
        (incf pos llen)
        (setf (char out pos) #\Newline)
        (incf pos)))))

(defun run-noninteractive-stdin (state &key prompt-p)
  "Line-oriented reader when stdin is piped/non-TTY.
Tracks incremental lexical nesting per line so multi-line Lisp forms, quotes, parens,
and heredocs avoid O(L^2) copying and re-parsing."
  (let ((acc-lines nil)
        (scan (make-stdin-scan-state)))
    (loop
      (when prompt-p
        (write-string (if acc-lines "... " "glish> "))
        (finish-output))
      (let ((line (read-line *standard-input* nil :eof)))
        (when (eq line :eof)
          (return (glish.env:shell-last-status state)))
        (push line acc-lines)
        (scan-stdin-line scan line)
        (when (stdin-scan-balanced-p scan)
          (let ((src (join-accumulated-lines acc-lines)))
            (handler-case
                (progn
                  (eval-string src state)
                  (setf acc-lines nil)
                  (reset-stdin-scan-state scan)
                  (when (glish.env:shell-exit-requested-p state)
                    (return (glish.env:shell-exit-code state))))
              (glish.ast:incomplete-input-error ()
                ;; Shell keyword nesting (if/for/while/case/trailing pipe): keep acc-lines as-is
                nil)
              (glish.eval:shell-exit-signal (sig)
                (return (glish.eval:shell-exit-signal-code sig)))
              (glish.ast:glish-parse-error (e)
                (setf acc-lines nil)
                (reset-stdin-scan-state scan)
                (format *error-output* "glish: parse error: ~A~%"
                        (glish.ast:parse-error-message e)))
              (error (e)
                (setf acc-lines nil)
                (reset-stdin-scan-state scan)
                (format *error-output* "glish: error: ~A~%" e)))))))))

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

(defun %parse-glish-cli-args (argv)
  "Parse standard POSIX/login shell flags (-l/--login, -i/--interactive, -c, -lc,
-h/--help, -v/--version, --) so login, agetty, sshd, foot, and side2 invoke glish cleanly.
Returns (values mode rest-args login-p interactive-p)."
  (let ((tail argv)
        (argv0 (first sb-ext:*posix-argv*))
        (login-p nil)
        (interactive-p nil)
        (command-mode nil))
    (when (and (stringp argv0) (> (length argv0) 0) (char= (char argv0 0) #\-))
      (setf login-p t))
    (loop while tail do
      (let ((arg (first tail)))
        (cond
          ((or (string= arg "-h") (string= arg "--help"))
           (return-from %parse-glish-cli-args (values :help nil login-p interactive-p)))
          ((or (string= arg "-v") (string= arg "--version"))
           (return-from %parse-glish-cli-args (values :version nil login-p interactive-p)))
          ((string= arg "--")
           (pop tail)
           (return))
          ((or (string= arg "-l") (string= arg "--login"))
           (setf login-p t)
           (pop tail))
          ((or (string= arg "-i") (string= arg "--interactive"))
           (setf interactive-p t)
           (pop tail))
          ((string= arg "-c")
           (setf command-mode t)
           (pop tail)
           (return))
          ;; Combined short flags like -lc, -cl, -il, -li, -ilc, -ic
          ((and (>= (length arg) 2)
                (char= (char arg 0) #\-)
                (char/= (char arg 1) #\-)
                (every (lambda (ch) (find ch "lic")) (subseq arg 1)))
           (loop for ch across (subseq arg 1) do
             (case ch
               (#\l (setf login-p t))
               (#\i (setf interactive-p t))
               (#\c (setf command-mode t))))
           (pop tail)
           (when command-mode (return)))
          (t
           (return)))))
    (cond
      (command-mode (values :command tail login-p interactive-p))
      ((null tail)  (values :repl nil login-p interactive-p))
      (t            (values :script tail login-p interactive-p)))))

(defun glish-main (&optional (argv (rest sb-ext:*posix-argv*)))
  "Standalone CLI entrypoint for glish."
  (glish.posix:load-posix-shim)
  (multiple-value-bind (mode rest-args login-p interactive-p)
      (%parse-glish-cli-args argv)
    (declare (ignore login-p))
    (let ((exit-code
            (case mode
              (:help
               (print-usage)
               0)
              (:version
               (format t "glish ~A (SBCL ~A)~%" +version+ (lisp-implementation-version))
               0)
              (:repl
               (let* ((state (glish.env:make-shell-state))
                      (tty (and (glish.posix:isa-tty-p 0) (glish.posix:isa-tty-p 1))))
                 (if (and tty (not (string-equal "dumb" (glish.env:shell-var state "TERM"))))
                     (run-interactive-repl state)
                     (progn
                       (when (or tty interactive-p) (load-user-init-file))
                       (run-noninteractive-stdin state :prompt-p tty)))))
              (:command
               (if (null (first rest-args))
                   (progn
                     (format *error-output* "glish: -c: option requires an argument~%")
                     2)
                   (let* ((cmd (first rest-args))
                          (script-name (or (second rest-args) "glish"))
                          (params (cddr rest-args))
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
              (:script
               (run-script-file (first rest-args) (rest rest-args))))))
      (sb-ext:exit :code (if (integerp exit-code) exit-code 0)))))
