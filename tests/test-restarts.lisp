;;;; test-restarts.lisp — Deterministic tests for glish.restarts (no TTY needed)
;;;;
;;;; Every interactive answer comes from a scripted *RESTART-READER-FN*, and all
;;;; menu/error output goes to a string stream, so the suite never touches the
;;;; terminal. Standalone:  sbcl --non-interactive --load tests/test-restarts.lisp

(in-package #:cl-user)

;;; Standalone runs load only what this suite needs: the package contracts and
;;; lisp/restarts.lisp (pure CL). Under the master suite glish is already loaded.
(eval-when (:compile-toplevel :load-toplevel :execute)
  (let* ((here (or *compile-file-truename* *load-truename*))
         (lisp-dir (merge-pathnames "../lisp/"
                                    (make-pathname :name nil :type nil :version nil
                                                   :defaults here))))
    (unless (find-package "GLISH.RESTARTS")
      (load (merge-pathnames "package.lisp" lisp-dir)))
    (let ((sym (find-symbol "MAP-WITH-RESTARTS" "GLISH.RESTARTS")))
      (unless (and sym (fboundp sym))
        (load (merge-pathnames "restarts.lisp" lisp-dir))))))

(defpackage #:glish.test-restarts
  (:use #:cl #:glish.restarts)
  (:export #:run-restarts-tests))

(in-package #:glish.test-restarts)

;;; ------------------------------------------------------------------------
;;; Harness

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

(defmacro check-equal (name expected form)
  (let ((want (gensym "WANT"))
        (got (gensym "GOT")))
    `(handler-case
         (let ((,want ,expected)
               (,got ,form))
           (if (equal ,want ,got)
               (incf *pass-count*)
               (progn
                 (incf *fail-count*)
                 (format *error-output* "  FAIL: ~A~%    expected: ~S~%    got:      ~S~%"
                         ,name ,want ,got))))
       (error (e)
         (incf *fail-count*)
         (format *error-output* "  ERROR in ~A: ~A~%" ,name e)))))

(defun call-scripted (answers interactive thunk)
  "Run THUNK with *RESTART-READER-FN* answering from ANSWERS (NIL once they
run out, i.e. end of input), *INTERACTIVE-RESTARTS-P* bound to INTERACTIVE and
restart output captured. Returns (values THUNK-VALUES-LIST OUTPUT PROMPTS
UNUSED-ANSWERS)."
  (let* ((out (make-string-output-stream))
         (queue (copy-list answers))
         (prompts '())
         (results (let ((*restart-output-stream* out)
                        (*interactive-restarts-p* interactive)
                        (*restart-reader-fn* (lambda (prompt)
                                               (push prompt prompts)
                                               (pop queue))))
                    (multiple-value-list (funcall thunk)))))
    (values results (get-output-stream-string out) (reverse prompts) queue)))

(defmacro scripted ((&rest answers) (&key (interactive t)) &body body)
  `(call-scripted (list ,@answers) ,interactive (lambda () ,@body)))

(defun tenfold-except-3 (x)
  (if (= x 3)
      (error 'glish-shell-error :message (format nil "item ~D is bad" x))
      (* x 10)))

(defun call-with-user-restarts (n thunk)
  "Run THUNK inside N nested USER-FIX restarts."
  (if (zerop n)
      (funcall thunk)
      (restart-case (call-with-user-restarts (1- n) thunk)
        (user-fix ()
          :report "Apply a user fix"
          :fixed))))

;;; ------------------------------------------------------------------------
;;; 1. Condition classes & reports

(defun test-conditions ()
  (let ((c (make-condition 'glish-command-not-found :name "frobnicate")))
    (check "command-not-found is a glish-shell-error" (typep c 'glish-shell-error))
    (check "glish-shell-error is an ERROR" (typep c 'error))
    (check-equal "command-not-found-name reader" "frobnicate" (command-not-found-name c))
    (check-equal "command-not-found report" "frobnicate: command not found"
                 (princ-to-string c)))
  (let ((c (make-condition 'glish-path-not-found :path "/no/such/dir")))
    (check "path-not-found is a glish-shell-error" (typep c 'glish-shell-error))
    (check-equal "path-not-found-path reader" "/no/such/dir" (path-not-found-path c))
    (check-equal "path-not-found report" "/no/such/dir: No such file or directory"
                 (princ-to-string c)))
  (let ((c (make-condition 'glish-permission-denied :path "/etc/shadow" :op :write)))
    (check "permission-denied is a glish-shell-error" (typep c 'glish-shell-error))
    (check-equal "permission-denied-path reader" "/etc/shadow" (permission-denied-path c))
    (check-equal "permission-denied-op reader" :write (permission-denied-op c))
    (check-equal "permission-denied report with op" "cannot write /etc/shadow: Permission denied"
                 (princ-to-string c)))
  (check-equal "permission-denied report without op" "/root: Permission denied"
               (princ-to-string (make-condition 'glish-permission-denied :path "/root")))
  (check-equal "permission-denied multi-word op" "cannot open directory /root: Permission denied"
               (princ-to-string (make-condition 'glish-permission-denied
                                                :path "/root" :op :open-directory)))
  (check-equal "glish-shell-error report uses message" "plain failure"
               (princ-to-string (make-condition 'glish-shell-error :message "plain failure")))
  (check-equal "path-not-found accepts a pathname" "/tmp/x.txt: No such file or directory"
               (princ-to-string (make-condition 'glish-path-not-found
                                                :path (pathname "/tmp/x.txt"))))
  (check-equal "signalled condition is caught as glish-shell-error" :caught
               (handler-case (error 'glish-command-not-found :name "x")
                 (glish-shell-error () :caught))))

;;; ------------------------------------------------------------------------
;;; 2. WITH-SHELL-RESTARTS, non-interactive

(defun test-with-shell-restarts-non-interactive ()
  (check-equal "normal completion returns (values result :ok)" '(3 :ok)
               (multiple-value-list (with-shell-restarts () (+ 1 2))))
  (check-equal "body forms run in order; last value returned" '(:second :ok)
               (multiple-value-list (with-shell-restarts () :first :second)))
  (multiple-value-bind (vals out prompts)
      (scripted () (:interactive nil)
        (with-shell-restarts (:context "frob" :default-value :dflt)
          (error 'glish-command-not-found :name "frob")))
    (check-equal "non-interactive error returns (values default :aborted)" '(:dflt :aborted) vals)
    (check-equal "non-interactive prints glish: context: error"
                 (format nil "glish: frob: frob: command not found~%") out)
    (check "non-interactive never prompts" (null prompts)))
  (multiple-value-bind (vals out)
      (scripted () (:interactive nil)
        (with-shell-restarts () (error "boom")))
    (check-equal "default-value defaults to NIL" '(nil :aborted) vals)
    (check-equal "no context: plain glish: error line" (format nil "glish: boom~%") out))
  (multiple-value-bind (vals out prompts)
      (scripted ("2" "42") (:interactive t)
        (with-shell-restarts (:context "forced" :interactive-p nil :default-value :dflt)
          (error "boom")))
    (check-equal ":interactive-p nil overrides *interactive-restarts-p*" '(:dflt :aborted) vals)
    (check "override prints the error" (search "glish: forced: boom" out))
    (check "override never prompts" (null prompts)))
  ;; Hygiene & evaluation rules
  (check-equal "RETURN in body reaches the caller's NIL block" :escaped
               (block nil
                 (with-shell-restarts () (return :escaped))
                 :not-reached))
  (let ((evaluated nil))
    (with-shell-restarts (:default-value (setf evaluated t)) :fine)
    (check "default-value is evaluated only on abort" (not evaluated)))
  (check-equal "warnings pass through untouched" '(:after :ok)
               (handler-bind ((warning #'muffle-warning))
                 (multiple-value-list
                  (with-shell-restarts (:interactive-p nil) (warn "just a warning") :after))))
  (let ((*restart-output-stream* (make-string-output-stream)))
    (check-equal "non-interactive output goes to *restart-output-stream*"
                 (format nil "glish: ls: /nope: No such file or directory~%")
                 (progn
                   (with-shell-restarts (:context "ls" :interactive-p nil)
                     (error 'glish-path-not-found :path "/nope"))
                   (get-output-stream-string *restart-output-stream*)))))

;;; ------------------------------------------------------------------------
;;; 3. WITH-SHELL-RESTARTS, interactive (menu: [1] retry, [2] use-value, [0] abort)

(defun test-with-shell-restarts-interactive ()
  ;; use-value
  (multiple-value-bind (vals out prompts left)
      (scripted ("2" "42") ()
        (with-shell-restarts (:context "calc")
          (error 'glish-shell-error :message "division by zero")))
    (check-equal "use-value recovers with the supplied value" '(42 :recovered) vals)
    (check "menu header shows context and error" (search "glish: calc: division by zero" out))
    (check "menu lists retry as [1]" (search "  [1] Retry calc" out))
    (check "menu lists use-value as [2]" (search "  [2] Use a Lisp value as the result of calc" out))
    (check "menu lists [0] Abort" (search "  [0] Abort calc" out))
    (check-equal "two prompts (choice, then value)" 2 (length prompts))
    (check "first prompt asks for a restart" (search "Restart [0-" (first prompts)))
    (check "second prompt asks for a Lisp value" (search "Value" (second prompts)))
    (check "all answers consumed" (null left)))
  (check-equal "use-value evaluates a Lisp form in glish-user" '((1 2 3) :recovered)
               (scripted ("2" "(list 1 2 (+ 1 2))") ()
                 (with-shell-restarts () (error "need a list"))))
  (check-equal "use-value reads a string value" '("fallback" :recovered)
               (scripted ("2" "\"fallback\"") ()
                 (with-shell-restarts () (error "need a string"))))
  (multiple-value-bind (vals out)
      (scripted ("2" "(error \"nope\")") ()
        (with-shell-restarts (:default-value :dflt) (error "boom")))
    (check-equal "use-value whose form fails aborts" '(:dflt :aborted) vals)
    (check "failed use-value form is reported" (search "glish: cannot use (error \"nope\"): nope" out)))
  (check-equal "use-value with empty value aborts" '(:dflt :aborted)
               (scripted ("2" "") ()
                 (with-shell-restarts (:default-value :dflt) (error "boom"))))
  ;; retry-command
  (let ((attempts 0))
    (multiple-value-bind (vals out prompts left)
        (scripted ("1") ()
          (with-shell-restarts (:context "flaky")
            (incf attempts)
            (when (< attempts 2)
              (error 'glish-path-not-found :path "/tmp/not-yet"))
            :done))
      (check-equal "retry-command re-runs body and succeeds" '(:done :ok) vals)
      (check-equal "body ran exactly twice" 2 attempts)
      (check "retry menu header shows the path error"
             (search "glish: flaky: /tmp/not-yet: No such file or directory" out))
      (check-equal "one prompt for one failure" 1 (length prompts))
      (check "retry answers consumed" (null left))))
  (let ((attempts 0))
    (multiple-value-bind (vals out prompts)
        (scripted ("1" "1" "0") ()
          (with-shell-restarts (:context "hopeless" :default-value :gave-up)
            (incf attempts)
            (error "still broken")))
      (declare (ignore out))
      (check-equal "retry twice then abort" '(:gave-up :aborted) vals)
      (check-equal "hopeless body ran three times" 3 attempts)
      (check-equal "three prompts for three failures" 3 (length prompts))))
  (let ((context-evaluations 0)
        (attempts 0))
    (scripted ("1") ()
      (with-shell-restarts (:context (progn (incf context-evaluations) "once"))
        (when (= (incf attempts) 1) (error "first try fails"))
        :ok))
    (check-equal "context form is evaluated once across retries" 1 context-evaluations))
  ;; abort-command, 0, EOF, empty and invalid answers
  (dolist (answers '(("0") () ("") ("99") ("-1") ("bogus")))
    (multiple-value-bind (vals out)
        (call-scripted answers t
                       (lambda ()
                         (with-shell-restarts (:context "doomed" :default-value :dflt)
                           (error "kaboom"))))
      (check-equal (format nil "answer ~S aborts cleanly" answers) '(:dflt :aborted) vals)
      (check (format nil "answer ~S still showed the menu" answers)
             (search "glish: doomed: kaboom" out))))
  ;; Choosing a restart by name
  (let ((attempts 0))
    (check-equal "restart chosen by name (retry-command)" '(:done :ok)
                 (scripted ("retry-command") ()
                   (with-shell-restarts ()
                     (when (= (incf attempts) 1) (error "once"))
                     :done))))
  (check-equal "restart chosen by name (USE-VALUE, any case)" '(7 :recovered)
               (scripted ("USE-VALUE" "7") ()
                 (with-shell-restarts () (error "boom"))))
  ;; User-defined restarts appear in the menu and can be chosen
  (multiple-value-bind (vals out)
      (scripted ("user-fix") ()
        (with-shell-restarts (:context "custom")
          (restart-case (error "needs the user fix")
            (user-fix ()
              :report "Apply a user fix"
              :fixed))))
    (check-equal "user-defined restart is invoked" '(:fixed :ok) vals)
    (check "user-defined restart is listed" (search "] Apply a user fix" out)))
  ;; Menu stays concise
  (multiple-value-bind (vals out)
      (scripted ("0") ()
        (call-with-user-restarts 12
                                 (lambda ()
                                   (with-shell-restarts (:context "many") (error "x")))))
    (check-equal "abort under many outer restarts" '(nil :aborted) vals)
    (check "menu lists up to [8]" (search "  [8] " out))
    (check "menu never lists [9]" (not (search "  [9] " out)))
    (check "glish restarts come before user restarts"
           (and (search "  [1] Retry many" out)
                (search "  [2] Use a Lisp value" out))))
  ;; *query-io* fallback when *restart-reader-fn* is NIL
  (let* ((qin (make-string-input-stream (format nil "2~%(* 6 7)~%")))
         (qout (make-string-output-stream))
         (out (make-string-output-stream))
         (vals (let ((*query-io* (make-two-way-stream qin qout))
                     (*restart-reader-fn* nil)
                     (*restart-output-stream* out))
                 (multiple-value-list
                  (with-shell-restarts (:context "qio" :interactive-p t)
                    (error "needs a value")))))
         (prompt-text (get-output-stream-string qout)))
    (check-equal "*query-io* fallback reads choice and value" '(42 :recovered) vals)
    (check "*query-io* fallback writes the prompt to *query-io*" (search "Restart [0-" prompt-text))
    (check "menu still goes to *restart-output-stream*"
           (search "glish: qio: needs a value" (get-output-stream-string out))))
  (check-equal "*query-io* EOF aborts" '(:dflt :aborted)
               (let ((*query-io* (make-two-way-stream (make-string-input-stream "")
                                                      (make-string-output-stream)))
                     (*restart-reader-fn* nil)
                     (*restart-output-stream* (make-string-output-stream)))
                 (multiple-value-list
                  (with-shell-restarts (:interactive-p t :default-value :dflt)
                    (error "eof"))))))

;;; ------------------------------------------------------------------------
;;; 4. PROMPT-AND-INVOKE-RESTART used directly

(defun test-prompt-directly ()
  (let ((out (make-string-output-stream))
        (returned :unset))
    (let ((result (let ((*restart-reader-fn* (constantly "0")))
                    (handler-case
                        (handler-bind ((error (lambda (c)
                                                (setf returned
                                                      (prompt-and-invoke-restart c :stream out)))))
                          (error "plain failure"))
                      (error () :propagated))))
          (text (get-output-stream-string out)))
      (check-equal "without abort-command the error propagates" :propagated result)
      (check "prompt-and-invoke-restart returns NIL without abort-command" (null returned))
      (check "header without context" (search "glish: plain failure" text))
      (check "[0] Abort entry is always printed" (search "  [0] Abort" text))))
  (let ((out (make-string-output-stream)))
    (check-equal ":context labels the header; chosen restart is invoked" :picked
                 (let ((*restart-reader-fn* (constantly "1")))
                   (restart-case
                       (handler-bind ((error (lambda (c)
                                               (prompt-and-invoke-restart
                                                c :stream out :context "direct"))))
                         (error "direct failure"))
                     (pick-me ()
                       :report "Pick me"
                       :picked))))
    (let ((text (get-output-stream-string out)))
      (check "direct header" (search "glish: direct: direct failure" text))
      (check "direct menu lists the restart" (search "  [1] Pick me" text)))))

;;; ------------------------------------------------------------------------
;;; 5. MAP-WITH-RESTARTS (menu: [1] skip-item, [2] use-value, [3] retry, [0] abort)

(defun test-map-with-restarts ()
  (check-equal "map without errors returns all results" '((10 20 30) :ok)
               (multiple-value-list (map-with-restarts (lambda (x) (* x 10)) '(1 2 3))))
  (check-equal "map over a vector" '((2 3 4) :ok)
               (multiple-value-list (map-with-restarts #'1+ #(1 2 3))))
  (check-equal "map over an empty list" '(nil :ok)
               (multiple-value-list (map-with-restarts #'1+ '())))
  ;; skip-item
  (multiple-value-bind (vals out prompts left)
      (scripted ("1") ()
        (map-with-restarts #'tenfold-except-3 '(1 2 3 4 5) :context "tenfold"))
    (check-equal "skip-item drops the bad element and keeps every good one"
                 '((10 20 40 50) :ok) vals)
    (check "map header shows context and error" (search "glish: tenfold: item 3 is bad" out))
    (check "map menu lists skip-item as [1]" (search "  [1] Skip item 3" out))
    (check "map menu lists use-value as [2]" (search "  [2] Use a Lisp value for item 3" out))
    (check "map menu lists retry as [3]" (search "  [3] Retry item 3" out))
    (check "map menu [0] aborts the map" (search "  [0] Abort tenfold" out))
    (check-equal "skip: one prompt" 1 (length prompts))
    (check "skip answers consumed" (null left)))
  ;; use-value
  (check-equal "use-value substitutes the replacement for the bad element"
               '((10 20 -1 40 50) :ok)
               (scripted ("2" "-1") ()
                 (map-with-restarts #'tenfold-except-3 '(1 2 3 4 5))))
  (check-equal "use-value accepts any Lisp form" '((10 20 (:replaced 3) 40) :ok)
               (scripted ("2" "(list :replaced 3)") ()
                 (map-with-restarts #'tenfold-except-3 '(1 2 3 4))))
  ;; retry-command on one element
  (let ((failed-once nil))
    (check-equal "retry re-runs the element and keeps order" '((10 20 30 40 50) :ok)
                 (scripted ("3") ()
                   (map-with-restarts (lambda (x)
                                        (when (and (= x 3) (not failed-once))
                                          (setf failed-once t)
                                          (error "transient failure on ~D" x))
                                        (* x 10))
                                      '(1 2 3 4 5)))))
  ;; abort-command keeps partial results
  (multiple-value-bind (vals out)
      (scripted ("0") ()
        (map-with-restarts #'tenfold-except-3 '(1 2 3 4 5)))
    (check-equal "abort stops the map and returns partial results" '((10 20) :aborted) vals)
    (check "abort report counts kept results" (search "  [0] Abort the map (keep 2 results so far)" out)))
  (check-equal "EOF aborts the map" '((10 20) :aborted)
               (scripted () ()
                 (map-with-restarts #'tenfold-except-3 '(1 2 3 4 5))))
  ;; several bad elements, mixed answers
  (check-equal "mixed skip / use-value / skip over several failures" '((1 3 99 5) :ok)
               (scripted ("1" "2" "99" "skip-item") ()
                 (map-with-restarts (lambda (x)
                                      (if (evenp x) (error "even ~D" x) x))
                                    '(1 2 3 4 5 6))))
  ;; Non-interactive: errors propagate to the caller, who may use the restarts
  (multiple-value-bind (vals out prompts)
      (scripted () (:interactive nil)
        (handler-case (map-with-restarts #'tenfold-except-3 '(1 2 3))
          (glish-shell-error () :caught)))
    (check-equal "non-interactive map re-signals to the caller" '(:caught) vals)
    (check "non-interactive map prints nothing" (string= "" out))
    (check "non-interactive map never prompts" (null prompts)))
  (check-equal "caller handler can invoke skip-item (function form)" '((10 20 40 50) :ok)
               (handler-bind ((glish-shell-error #'skip-item))
                 (multiple-value-list
                  (map-with-restarts #'tenfold-except-3 '(1 2 3 4 5) :interactive-p nil))))
  (check-equal "caller handler can invoke use-value" '((10 20 0 40) :ok)
               (handler-bind ((error (lambda (c) (use-value 0 c))))
                 (multiple-value-list
                  (map-with-restarts #'tenfold-except-3 '(1 2 3 4) :interactive-p nil))))
  (check-equal "caller handler can invoke abort-command" '((10 20) :aborted)
               (handler-bind ((error #'abort-command))
                 (multiple-value-list
                  (map-with-restarts #'tenfold-except-3 '(1 2 3 4) :interactive-p nil))))
  (check-equal "use-value invoked interactively reads its value via the reader"
               '((1 7 3) :ok)
               (scripted ("7") (:interactive nil)
                 (handler-bind ((error (lambda (c)
                                         (invoke-restart-interactively
                                          (find-restart 'use-value c)))))
                   (map-with-restarts (lambda (x) (if (= x 2) (error "bad") x))
                                      '(1 2 3))))))

;;; ------------------------------------------------------------------------
;;; 6. Nesting & restart functions

(defun test-nesting ()
  (check-equal "non-interactive: outer with-shell-restarts aborts the whole command"
               '(:outer-aborted :aborted)
               (scripted () (:interactive nil)
                 (with-shell-restarts (:context "outer" :default-value :outer-aborted)
                   (map-with-restarts (lambda (x) (if (= x 2) (error "bad") x)) '(1 2 3))
                   :finished)))
  (multiple-value-bind (vals out)
      (scripted ("1") ()
        (with-shell-restarts (:context "outer")
          (map-with-restarts (lambda (x) (if (= x 2) (error "bad") x)) '(1 2 3))))
    (check-equal "interactive: inner map restarts handle the error" '((1 3) :ok) vals)
    (check "outer abort-command is still offered in the menu" (search "] Abort outer" out)))
  (check "skip-item returns NIL without a restart" (null (skip-item)))
  (check "retry-command returns NIL without a restart" (null (retry-command)))
  (check "abort-command returns NIL without a restart" (null (abort-command))))

;;; ------------------------------------------------------------------------

(defun run-restarts-tests ()
  (setf *pass-count* 0 *fail-count* 0)
  (format t "~&=== glish Restart Tests ===~%")
  (test-conditions)
  (test-with-shell-restarts-non-interactive)
  (test-with-shell-restarts-interactive)
  (test-prompt-directly)
  (test-map-with-restarts)
  (test-nesting)
  (format t "Restart tests: ~D passed, ~D failed~%" *pass-count* *fail-count*)
  (zerop *fail-count*))

(unless (member :glish-running-master-suite *features*)
  (unless (run-restarts-tests)
    (sb-ext:exit :code 1)))
