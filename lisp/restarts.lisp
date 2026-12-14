;;;; restarts.lisp — Shell conditions & interactive restarts for glish
;;;;
;;;; Pure Common Lisp, no dependencies. Gives shell commands and Lisp pipeline
;;;; code a small restart protocol:
;;;;
;;;;   ABORT-COMMAND  give up on the current command (or map) cleanly
;;;;   RETRY-COMMAND  run the command (or the current item) again
;;;;   SKIP-ITEM      drop the current element of MAP-WITH-RESTARTS
;;;;   USE-VALUE      (CL standard) substitute a value supplied as a Lisp form
;;;;
;;;; On an interactive terminal (*INTERACTIVE-RESTARTS-P*) an error shows a
;;;; compact numbered menu; otherwise the error is printed and the command is
;;;; aborted. *RESTART-READER-FN* lets tests and front ends script the answers.

(in-package #:glish.restarts)

;;; ------------------------------------------------------------------------
;;; Configuration specials

(defvar *interactive-restarts-p* nil
  "When true, WITH-SHELL-RESTARTS and MAP-WITH-RESTARTS offer a restart menu
on errors instead of printing the error and aborting. main.lisp enables this
on interactive TTYs.")

(defvar *restart-reader-fn* nil
  "NIL, or a function of one argument (a prompt string) that returns the
user's answer as a string, or NIL for end of input. When NIL, the prompt is
written to *QUERY-IO* and a line is read from it.")

(defvar *restart-output-stream* nil
  "Stream for restart menus and error lines. NIL means *ERROR-OUTPUT*.")

(defparameter *max-menu-restarts* 8
  "Most restarts a menu lists, not counting the [0] Abort entry.")

(defun restart-output-stream ()
  (or *restart-output-stream* *error-output*))

;;; ------------------------------------------------------------------------
;;; Text helpers

(defun truncate-text (text &optional (limit 60))
  "TEXT on one line, cut to LIMIT characters with a trailing ellipsis."
  (let ((line (substitute #\Space #\Newline text)))
    (if (> (length line) limit)
        (concatenate 'string (subseq line 0 (max 0 (- limit 3))) "...")
        line)))

(defun safe-princ (object)
  "PRINC-TO-STRING that never signals (a broken :REPORT must not kill the menu)."
  (handler-case (princ-to-string object)
    (error () (format nil "#<~A>" (type-of object)))))

(defun brief (object)
  "Short readable rendering of OBJECT for restart reports."
  (truncate-text
   (handler-case
       (let ((*print-pretty* nil)
             (*print-readably* nil)
             (*print-length* 8)
             (*print-level* 3))
         (prin1-to-string object))
     (error () "#<unprintable>"))))

(defun normalize-context (context)
  "CONTEXT, or NIL when it is NIL or the empty string."
  (if (and (stringp context) (zerop (length context)))
      nil
      context))

(defun context-label (context default)
  (let ((context (normalize-context context)))
    (if context
        (truncate-text (safe-princ context))
        default)))

(defun error-line (condition context)
  "The one-line error header: glish: [CONTEXT: ]CONDITION"
  (format nil "glish: ~@[~A: ~]~A"
          (normalize-context context)
          (safe-princ condition)))

(defun op-label (op)
  "Human text for a permission operation: :OPEN-DIRECTORY -> \"open directory\"."
  (if (symbolp op)
      (substitute #\Space #\- (string-downcase (symbol-name op)))
      (safe-princ op)))

;;; ------------------------------------------------------------------------
;;; Conditions

(define-condition glish-shell-error (error)
  ((message :initarg :message :initform nil :reader glish-shell-error-message))
  (:documentation "Base class of errors raised by the glish shell itself.")
  (:report (lambda (condition stream)
             (princ (or (glish-shell-error-message condition) "shell error")
                    stream))))

(define-condition glish-command-not-found (glish-shell-error)
  ((name :initarg :name :initform nil :reader command-not-found-name))
  (:documentation "No builtin, function, defcmd or executable matches NAME.")
  (:report (lambda (condition stream)
             (format stream "~@[~A: ~]~A"
                     (command-not-found-name condition)
                     (or (glish-shell-error-message condition)
                         "command not found")))))

(define-condition glish-path-not-found (glish-shell-error)
  ((path :initarg :path :initform nil :reader path-not-found-path))
  (:documentation "A file or directory named by PATH does not exist.")
  (:report (lambda (condition stream)
             (format stream "~@[~A: ~]~A"
                     (path-not-found-path condition)
                     (or (glish-shell-error-message condition)
                         "No such file or directory")))))

(define-condition glish-permission-denied (glish-shell-error)
  ((path :initarg :path :initform nil :reader permission-denied-path)
   (op :initarg :op :initform nil :reader permission-denied-op))
  (:documentation "OP (a keyword such as :READ, :WRITE, :EXECUTE, or a string)
on PATH was refused by the operating system.")
  (:report (lambda (condition stream)
             (let ((path (permission-denied-path condition))
                   (op (permission-denied-op condition))
                   (message (or (glish-shell-error-message condition)
                                "Permission denied")))
               (cond ((and op path)
                      (format stream "cannot ~A ~A: ~A" (op-label op) path message))
                     (path
                      (format stream "~A: ~A" path message))
                     (op
                      (format stream "cannot ~A: ~A" (op-label op) message))
                     (t
                      (princ message stream)))))))

;;; ------------------------------------------------------------------------
;;; Restart functions (like CL:CONTINUE / CL:USE-VALUE: usable as handlers,
;;; e.g. (handler-bind ((error #'skip-item)) ...)). Each returns NIL when no
;;; such restart is active.

(defun abort-command (&optional condition)
  "Invoke the innermost ABORT-COMMAND restart for CONDITION, if any."
  (let ((restart (find-restart 'abort-command condition)))
    (when restart
      (invoke-restart restart))))

(defun retry-command (&optional condition)
  "Invoke the innermost RETRY-COMMAND restart for CONDITION, if any."
  (let ((restart (find-restart 'retry-command condition)))
    (when restart
      (invoke-restart restart))))

(defun skip-item (&optional condition)
  "Invoke the innermost SKIP-ITEM restart for CONDITION, if any."
  (let ((restart (find-restart 'skip-item condition)))
    (when restart
      (invoke-restart restart))))

;;; ------------------------------------------------------------------------
;;; Reading the user's answers

(defun read-restart-input (prompt)
  "Ask PROMPT via *RESTART-READER-FN* (or *QUERY-IO*). Return the trimmed
answer string, or NIL on end of input."
  (let ((answer (if *restart-reader-fn*
                    (funcall *restart-reader-fn* prompt)
                    (progn
                      (write-string prompt *query-io*)
                      (finish-output *query-io*)
                      (read-line *query-io* nil nil)))))
    (cond ((null answer) nil)
          ((stringp answer)
           (string-trim '(#\Space #\Tab #\Return #\Newline) answer))
          (t (safe-princ answer)))))

(defun read-restart-value (stream)
  "Read a Lisp form and evaluate it in GLISH-USER.
Return (values VALUE T), or (values NIL NIL) on empty input, end of input,
or a read/evaluation error (reported on STREAM)."
  (let ((text (read-restart-input "Value (Lisp form): ")))
    (if (or (null text) (zerop (length text)))
        (values nil nil)
        (handler-case
            (let ((*package* (or (find-package "GLISH-USER") *package*)))
              (values (eval (read-from-string text)) t))
          (error (e)
            (format stream "~&glish: cannot use ~A: ~A~%" text (safe-princ e))
            (finish-output stream)
            (values nil nil))))))

(defun interactive-value-args ()
  "Argument list for a USE-VALUE restart invoked interactively. If no value
can be read, abort the command instead (or fall back to NIL)."
  (multiple-value-bind (value ok) (read-restart-value (restart-output-stream))
    (if ok
        (list value)
        (let ((abort (find-restart 'abort-command)))
          (if abort
              (invoke-restart abort)
              (list nil))))))

;;; ------------------------------------------------------------------------
;;; The restart menu

(defun implementation-symbol-p (symbol)
  "True when SYMBOL belongs to the Lisp implementation or an IDE backend
(SBCL toplevel restarts such as EXIT are not shell choices)."
  (let ((package (symbol-package symbol)))
    (and package
         (let ((name (package-name package)))
           (some (lambda (prefix)
                   (and (>= (length name) (length prefix))
                        (string= prefix name :end2 (length prefix))))
                 '("SB-" "SB!" "SWANK" "SLYNK"))))))

(defun listable-restart-p (restart)
  (let ((name (restart-name restart)))
    (and name (not (implementation-symbol-p name)))))

(defun restart-rank (restart)
  "0 for the glish restart protocol (and the value-supplying USE-VALUE and
STORE-VALUE), 1 for everything else, e.g. CONTINUE and user-defined restarts,
which keep their innermost-first order (so a top-level CONTINUE, such as
SBCL's \"Ignore runtime option --load\", never outranks a user's own restart),
2 for CL:ABORT (top-level escapes go last)."
  (case (restart-name restart)
    ((retry-command skip-item abort-command use-value store-value) 0)
    ((abort) 2)
    (t 1)))

(defun menu-restarts (condition)
  "Return (values MENU ABORT): ABORT is the innermost ABORT-COMMAND restart
(offered as [0]); MENU is the other listable restarts, glish ones first,
innermost first within a rank, at most *MAX-MENU-RESTARTS* of them."
  (let* ((all (compute-restarts condition))
         (abort (find 'abort-command all :key #'restart-name))
         (candidates (remove-if-not (lambda (restart)
                                      (and (not (eq restart abort))
                                           (listable-restart-p restart)))
                                    all))
         (ordered (stable-sort (copy-list candidates) #'< :key #'restart-rank)))
    (values (subseq ordered 0 (min (length ordered) *max-menu-restarts*))
            abort)))

(defun choose-restart (answer restarts)
  "The restart ANSWER picks from RESTARTS (a 1-based number or a restart
name such as \"skip-item\"), or NIL for 0, empty, end of input or invalid."
  (when (and answer (plusp (length answer)))
    (let ((number (ignore-errors (parse-integer answer))))
      (if number
          (and (<= 1 number (length restarts))
               (nth (1- number) restarts))
          (find answer restarts
                :key (lambda (restart) (symbol-name (restart-name restart)))
                :test #'string-equal)))))

(defun prompt-and-invoke-restart (condition &key (stream (restart-output-stream))
                                                 (context nil))
  "Show CONDITION and a numbered menu of applicable restarts on STREAM, read
the choice, and invoke it. USE-VALUE (and STORE-VALUE) read a Lisp form that
is evaluated in GLISH-USER. Choice 0, empty or invalid input, end of input,
or a value that cannot be evaluated invokes ABORT-COMMAND when one is active;
otherwise this returns NIL (so a handler calling it declines)."
  (multiple-value-bind (restarts abort) (menu-restarts condition)
    (format stream "~&~A~%" (error-line condition context))
    (loop for restart in restarts
          for index from 1
          do (format stream "  [~D] ~A~%" index (safe-princ restart)))
    (format stream "  [0] ~A~%" (if abort (safe-princ abort) "Abort"))
    (finish-output stream)
    (flet ((give-up ()
             (when abort
               (invoke-restart abort))
             nil))
      (let ((choice (choose-restart
                     (read-restart-input
                      (format nil "Restart [0-~D]: " (length restarts)))
                     restarts)))
        (cond ((null choice)
               (give-up))
              ((member (restart-name choice) '(use-value store-value))
               (multiple-value-bind (value ok) (read-restart-value stream)
                 (if ok
                     (invoke-restart choice value)
                     (give-up))))
              (t
               ;; Zero-argument restarts behave exactly like INVOKE-RESTART;
               ;; restarts with an :INTERACTIVE function can still collect args.
               (invoke-restart-interactively choice)))))))

;;; ------------------------------------------------------------------------
;;; WITH-SHELL-RESTARTS

(defun report-abort-command (stream context)
  (format stream "Abort ~A" (context-label context "the command")))

(defun report-retry-command (stream context)
  (format stream "Retry ~A" (context-label context "the command")))

(defun report-use-value (stream context)
  (format stream "Use a Lisp value as the result~@[ of ~A~]"
          (context-label context nil)))

(defun handle-shell-error (condition context interactive-p own-abort)
  "Handler body for WITH-SHELL-RESTARTS. Interactive: run the menu.
Otherwise print the error line and invoke OWN-ABORT, the ABORT-COMMAND
restart of this WITH-SHELL-RESTARTS (not one nested inside its body)."
  (if interactive-p
      (prompt-and-invoke-restart condition :context context)
      (let ((stream (restart-output-stream)))
        (format stream "~&~A~%" (error-line condition context))
        (finish-output stream)
        (when own-abort
          (invoke-restart own-abort)))))

(defmacro with-shell-restarts ((&key context
                                     (interactive-p '*interactive-restarts-p*)
                                     (default-value nil))
                               &body body)
  "Run BODY with ABORT-COMMAND, RETRY-COMMAND and USE-VALUE restarts.

Returns (values RESULT :OK) when BODY completes, (values DEFAULT-VALUE
:ABORTED) after ABORT-COMMAND, or (values VALUE :RECOVERED) after USE-VALUE.
RETRY-COMMAND runs BODY again. An ERROR in BODY shows the restart menu when
INTERACTIVE-P (evaluated once, on entry) is true; otherwise it prints
\"glish: CONTEXT: ERROR\" to *RESTART-OUTPUT-STREAM* (or *ERROR-OUTPUT*) and
aborts. CONTEXT is evaluated once and labels the messages; DEFAULT-VALUE is
evaluated only when the command is aborted. BODY may not start with
declarations."
  (let ((ctx (gensym "CONTEXT"))
        (interactive (gensym "INTERACTIVE"))
        (outer (gensym "WITH-SHELL-RESTARTS"))
        (retry (gensym "RETRY"))
        (own-abort (gensym "OWN-ABORT"))
        (condition (gensym "CONDITION"))
        (report-stream (gensym "STREAM"))
        (value (gensym "VALUE")))
    `(let ((,ctx ,context)
           (,interactive ,interactive-p))
       (block ,outer
         (tagbody
          ,retry
            (restart-case
                (let ((,own-abort (find-restart 'abort-command)))
                  (return-from ,outer
                    (values (handler-bind
                                ((error (lambda (,condition)
                                          (handle-shell-error ,condition ,ctx
                                                              ,interactive ,own-abort))))
                              ,@body)
                            :ok)))
              (abort-command ()
                :report (lambda (,report-stream)
                          (report-abort-command ,report-stream ,ctx))
                (return-from ,outer (values ,default-value :aborted)))
              (retry-command ()
                :report (lambda (,report-stream)
                          (report-retry-command ,report-stream ,ctx))
                (go ,retry))
              (use-value (,value)
                :report (lambda (,report-stream)
                          (report-use-value ,report-stream ,ctx))
                :interactive interactive-value-args
                (return-from ,outer (values ,value :recovered)))))))))

;;; ------------------------------------------------------------------------
;;; MAP-WITH-RESTARTS

(defun map-with-restarts (fn sequence &key (interactive-p *interactive-restarts-p*)
                                           (context nil))
  "Call FN on each element of SEQUENCE (a list or vector) and collect the
results in a fresh list, with per-element restarts:

  SKIP-ITEM      omit this element and continue
  USE-VALUE      collect a replacement value for this element and continue
  RETRY-COMMAND  call FN on this element again
  ABORT-COMMAND  stop the whole map, keeping the results collected so far

Returns (values RESULTS :OK), or (values PARTIAL-RESULTS :ABORTED) after
ABORT-COMMAND. When INTERACTIVE-P is true an error shows the restart menu;
otherwise the error propagates unchanged, so the caller's handlers (or an
enclosing WITH-SHELL-RESTARTS) decide, and may invoke these restarts."
  (check-type sequence sequence)
  (let ((results '())
        (status :ok)
        (context (normalize-context context)))
    (flet ((on-error (condition)
             (when interactive-p
               (prompt-and-invoke-restart condition :context context))))
      (restart-case
          (map nil
               (lambda (item)
                 (block next-item
                   (tagbody
                    retry
                      (restart-case
                          (progn
                            (push (handler-bind ((error #'on-error))
                                    (funcall fn item))
                                  results)
                            (return-from next-item))
                        (skip-item ()
                          :report (lambda (stream)
                                    (format stream "Skip item ~A" (brief item)))
                          (return-from next-item))
                        (use-value (value)
                          :report (lambda (stream)
                                    (format stream "Use a Lisp value for item ~A"
                                            (brief item)))
                          :interactive interactive-value-args
                          (push value results)
                          (return-from next-item))
                        (retry-command ()
                          :report (lambda (stream)
                                    (format stream "Retry item ~A" (brief item)))
                          (go retry))))))
               sequence)
        (abort-command ()
          :report (lambda (stream)
                    (format stream "Abort ~A (keep ~D result~:P so far)"
                            (context-label context "the map")
                            (length results)))
          (setf status :aborted))))
    (values (nreverse results) status)))
