;;;; test-completion.lisp — Local, deterministic interfaces and terminal layouts

(defpackage #:generix.completion-test
  (:use #:cl #:glish.defcmd)
  (:export #:run-command #:inspect-desktop #:*workspace* #:with-workspace))
(in-package #:generix.completion-test)

(defvar *workspace* "hidden value" "Currently focused workspace.")
(defvar *command-registry* (make-hash-table :test #'equal))
(setf (gethash "tile-left" *command-registry*)
      '(:doc "Tile the focused window." :usage "tile-left WINDOW"))

(defun run-command (name) (error "Should not dispatch ~A" name))
(defun inspect-desktop (workspace &key detail)
  "Inspect the running desktop."
  (list workspace detail))
(defun hidden-helper () nil)
(defmacro with-workspace (name &body body)
  "Bind the selected workspace."
  (list* 'let (list (list '*workspace* name)) body))

(defun install-command ()
  (defcmd gx-workspaces ()
    "List desktop workspaces."
    (error "Completion must never run a command.")))

(defpackage #:lilac.completion-test
  (:use #:cl #:glish.defcmd)
  (:export #:inspect-services))
(in-package #:lilac.completion-test)

(defun inspect-services (&optional host)
  "List active services."
  host)
(defun install-command ()
  (defcmd lx-services () "Service status." nil))

(defpackage #:glish.test-completion
  (:use #:cl #:glish.complete #:glish.editor #:glish.env)
  (:export #:run-completion-tests))
(in-package #:glish.test-completion)

(defvar *passed*)
(defvar *failed*)
(defvar *state*)

(defmacro check (description form)
  `(handler-case
       (if ,form (incf *passed*)
           (progn (incf *failed*) (format *error-output* "FAIL ~A~%" ,description)))
     (error (condition)
       (incf *failed*)
       (format *error-output* "ERROR ~A ~A~%" ,description condition))))

(defun query (text)
  (complete-input text (length text) *state*))

(defun match (text name)
  (find name (completion-items (query text)) :key #'candidate-text :test #'string=))

(defun install-commands ()
  (generix.completion-test::install-command)
  (lilac.completion-test::install-command)
  (glish.defcmd:defcmd inspect-test
      ((action :choices '("start" "stop" "status") :doc "Select an operation.")
       (target :default "all" :choices '("all" "one"))
       &key (verbose nil :short #\v :flag t :doc "Show more detail.")
            (mode "text" :short #\m :choices '("text" "json") :doc "Output format.")
            (host nil :short #\h :doc "Select host."))
    "Inspect the target."
    (error "Completion must never execute the command.")))

(defun test-shell-items ()
  (let ((item (match "ech" "echo")))
    (check "builtin wins over PATH" (eq (candidate-kind item) :builtin))
    (check "builtin syntax and help" (and (search "WORD" (candidate-signature item))
                                          (search "Print words" (candidate-summary item)))))
  (let ((item (match "inspect-t" "inspect-test")))
    (check "defcmd metadata" (and (eq (candidate-kind item) :defcmd)
                                  (search "ACTION [TARGET]" (candidate-signature item))
                                  (string= (candidate-summary item) "Inspect the target.")
                                  (string= (candidate-source item) "GLISH.TEST-COMPLETION")))
    (check "defcmd flags and subcommands"
           (and (member "--verbose" (candidate-options item) :test #'equal)
                (equal '("start" "stop" "status") (candidate-subcommands item)))))
  (let ((item (match "true | inspect-test --no" "--no-verbose")))
    (check "negative flag from current pipeline stage"
           (and (eq :option (candidate-kind item))
                (search "-v" (candidate-signature item))
                (search "Show more" (candidate-summary item)))))
  (check "short h can belong to the command"
         (search "Select host" (candidate-summary (match "inspect-test -h" "-h"))))
  (check "automatic help" (search "help" (candidate-summary (match "inspect-test --h" "--help"))))
  (check "option docs with choices"
         (search "text, json" (candidate-summary (match "inspect-test -m" "-m"))))
  (check "long option value" (match "inspect-test --mode=j" "--mode=json"))
  (check "separate value in short cluster" (match "inspect-test -vm j" "json"))
  (check "long option value precedes subcommand"
         (eq :subcommand (candidate-kind (match "inspect-test --mode text st" "status"))))
  (check "ignore quoted separators and assignments"
         (search "operation" (candidate-summary (match "true && A=B inspect-test -h 'a | b' sta" "start"))))
  (check "attached short option consumes no positional"
         (match "inspect-test -vmjson status o" "one"))
  (check "stop offering flags after --" (not (match "inspect-test -- --" "--help")))
  (check "explicit redirect needs path" (eq :path (completion-kind (query "inspect-test > "))))
  (check "sorted strings and structured items agree"
         (let ((res (query "inspect-test st")))
           (and (equal (completion-candidates res) '("start" "status" "stop"))
                (equal (completion-candidates res) (map 'list #'candidate-text (completion-items res)))
                (equal (completion-common-prefix res) "st"))))
  (let ((item (match "echo lisp/compl" "lisp/complete.lisp")))
    (check "path metadata" (and (eq :path (candidate-kind item)) (candidate-source item))))
  (set-shell-var *state* "COMPLETE_TEST" "sensitive-data" :export-p t)
  (let ((item (match "echo $COMPLETE_T" "$COMPLETE_TEST")))
    (check "exported variable metadata does not leak values"
           (and (eq :var (candidate-kind item)) (search "Exported" (candidate-summary item))
                (not (search "sensitive-data" (candidate-summary item))))))
  (check "variable inside double quotes" (match "echo \"$COMPLETE_T" "$COMPLETE_TEST"))
  (check "braced variable" (match "echo ${COMPLETE_T" "${COMPLETE_TEST}")))

(defun test-lisp-items ()
  (let ((item (match ",(mapca" "mapcar")))
    (check "SBCL function arglist" (search "&rest" (candidate-signature item)))
    (check "live function docs" (plusp (length (candidate-summary item)))))
  (check "pure Lisp mode"
         (member "mapcar" (completion-candidates (complete-input "(mapca" 6 *state* :lisp-mode-p t))
                 :test #'equal))
  (let ((item (match "echo λ@(generix.completion-test:ins" "generix.completion-test:inspect-desktop")))
    (check "live Generix function"
           (and (eq :lisp-fn (candidate-kind item)) (search "&key detail" (candidate-signature item))
                (search "running desktop" (candidate-summary item)))))
  (let ((item (match "λ(generix.completion-test:with" "generix.completion-test:with-workspace")))
    (check "live macro metadata"
           (and (eq :lisp-macro (candidate-kind item)) (search "&body" (candidate-signature item))
                (search "Bind" (candidate-summary item)))))
  (let ((item (match ",(generix.completion-test:*wo" "generix.completion-test:*workspace*")))
    (check "live Lisp variable" (and (eq :lisp-var (candidate-kind item))
                                     (string= (candidate-summary item) "Currently focused workspace."))))
  (check "public and private access"
         (and (null (match ",(generix.completion-test:hidden" "generix.completion-test:hidden-helper"))
              (match ",(generix.completion-test::hidden" "generix.completion-test::hidden-helper")))
  (check "package badge" (eq :generix (candidate-kind (match ",(generix." "generix.completion-test:"))))
  (check "unqualified operation discovers qualified LILAC symbol"
         (match "λ(inspect-serv" "lilac.completion-test:inspect-services"))
  (check "absent integration" (null (completion-candidates (query "λ(generix.no-such-pkg:"))))
  (check "Generix defcmd" (eq :generix (candidate-kind (match "gx-work" "gx-workspaces"))))
  (check "LILAC defcmd" (eq :lilac-os (candidate-kind (match "lx-ser" "lx-services"))))
  (let ((item (match ",(generix.completion-test:run-command til" "\"tile-left\"")))
    (check "live registry with readable insertion syntax"
           (and (eq :generix (candidate-kind item)) (search "focused" (candidate-summary item))
                (string= "tile-left WINDOW" (candidate-signature item)))))
  (check "complete a partially quoted registry key"
         (match ",(generix.completion-test:run-command \"til" "\"tile-left\""))
  (check "shell prompt offers an integrated Lisp opener"
         (match "lilac.compl" ",(lilac.completion-test:"))
  (check "registry lookup is restricted to command arguments"
         (not (match ",(generix.completion-test:inspect-desktop til" "\"tile-left\""))))

(defun test-panel ()
  (let* ((res (query "inspect-test"))
         (wide (glish.editor::completion-panel-lines res 0 110 10))
         (narrow (glish.editor::completion-panel-lines res 0 35 10)))
    (check "wide panel shows source, signature, choices, flags and docstring"
           (every (lambda (needle) (some (lambda (s) (search needle s)) wide))
                  '("GLISH.TEST-COMPLETION" "│" "ACTION" "Choices" "Options" "Inspect the target.")))
    (check "narrow panel stacks usage under the list"
           (and (notany (lambda (s) (search "│" s)) narrow)
                (search "defcmd" (second narrow))
                (search "Usage" (third narrow)))))
  (let ((res (query ",(cl:ma")))
    (check "selection remains visible after scrolling past the first page"
           (let* ((last (1- (length (completion-items res))))
                  (lines (glish.editor::completion-panel-lines res last 96 9)))
             (and (> last 16)
                  (some (lambda (line) (and (search "[1;7m" line)
                                            (search (candidate-text (aref (completion-items res) last)) line)))
                        lines))))
    (check "panel never wraps or exceeds available height"
           (loop for cols in '(1 2 5 10 20 30 45 74 75 76 80 120 200)
                 always (loop for rows from 0 to 14
                              for lines = (glish.editor::completion-panel-lines res 2 cols rows)
                              always (and (<= (length lines) rows)
                                          (every (lambda (s) (< (glish.editor::strip-ansi-length s) cols))
                                                 lines))))))
  (glish.defcmd:defcmd untrusted-test () "Overridden below." nil)
  (setf (glish.defcmd:defcmd-entry-doc (glish.defcmd:find-defcmd "untrusted-test"))
        (format nil "Hello~C[2J~%~C~A" #\Escape #\Bel (make-string 50 :initial-element #\日)))
  (check "untrusted controls and wide characters fit safely"
         (loop for s in (glish.editor::completion-panel-lines (query "untrusted-test") 0 34 9)
               always (and (< (glish.editor::strip-ansi-length s) 34)
                           (not (search (format nil "~C[2J" #\Escape) s))
                           (not (find #\Bel s)) (not (find #\Newline s))))))

(defun test-navigation ()
  (let* ((ed (make-editor-state :shell-state *state* :mode :vi))
         (text "inspect-test st"))
    (editor-handle-key ed (list :paste text))
    (editor-handle-key ed '(:shift-tab))
    (check "reverse starts at the last match" (= 2 (glish.editor::editor-state-comp-index ed)))
    (loop for key in '(:tab :right :down :up :shift-tab :left)
          for expected in '(0 1 2 1 0 2)
          do (editor-handle-key ed (list key))
             (check "wrap in each direction"
                    (= expected (glish.editor::editor-state-comp-index ed))))
    (check "browsing preserves text" (string= text (editor-text ed)))
    (multiple-value-bind (frame row panel) (render-editor-frame ed "> " 80 :rows 8)
      (check "save and restore cursor in initial render"
             (and (search (format nil "~C7" #\Escape) frame)
                  (search (format nil "~C8" #\Escape) frame)
                  (search "stop" frame) (zerop row)))
      (editor-handle-key ed '(:down))
      (let ((update (render-editor-frame ed "> " 80 :rows 8 :prev-panel panel)))
        (check "cycling redraws changed lines without clearing prompt"
               (and (search "[K" update) (search "start" update)
                    (not (search "[J" update)) (not (find #\Newline update)))))
      (let ((resized (render-editor-frame ed "> " 25 :rows 5 :prev-panel panel)))
        (check "resize clears old panel and accounts for available space"
               (and (search "[J" resized) (<= (count #\Newline resized) 4))))
      (editor-handle-key ed '(:escape))
      (check "escape in vi insert preserves input and mode"
             (and (null (editor-completions ed)) (eq (editor-vi-state ed) :insert)
                  (equal text (editor-text ed)) (= (editor-cursor ed) (length text))))
      (let ((cleared (render-editor-frame ed "> " 80 :prev-panel panel)))
        (check "cancel erases stale rows and shows cursor"
               (and (search "[J" cleared) (search "[?25h" cleared)
                    (not (search "stop" cleared))))))
    (editor-handle-key ed '(:tab))
    (editor-handle-key ed '(:ctrl #\g))
    (check "Ctrl-G cancels" (and (null (editor-completions ed)) (equal text (editor-text ed))))
    (editor-handle-key ed '(:tab))
    (editor-handle-key ed '(:down))
    (editor-handle-key ed '(:enter))
    (check "Enter inserts only" (and (equal (editor-text ed) "inspect-test status ")
                                    (not (editor-completions ed)) (not (editor-done-p ed))))
    (editor-handle-key ed '(:ctrl #\_))
    (check "one undo reverts acceptance" (equal text (editor-text ed))))
  (let ((ed (make-editor-state :shell-state *state* :text ",(mapca)" :cursor 7)))
    (editor-handle-key ed '(:tab))
    (editor-handle-key ed '(:right))
    (editor-handle-key ed '(:enter))
    (check "Lisp insertion preserves closing delimiter" (equal (editor-text ed) ",(mapcar)")))
  (dolist (case '(("echo ${COMPLETE_T}" "echo ${COMPLETE_TEST}")
                  (",(generix.completion-test:run-command \"til\"" ",(generix.completion-test:run-command \"tile-left\"")))
    (destructuring-bind (text expected) case
      (let ((ed (make-editor-state :shell-state *state* :text text :cursor (1- (length text)))))
        (editor-handle-key ed '(:tab))
        (editor-handle-key ed '(:enter))
        (check "reuse existing closing delimiter" (equal (editor-text ed) expected)))))
  (let* ((text (format nil "echo first~%echo ,(mapca"))
         (ed (make-editor-state :shell-state *state* :text text :cursor (length text))))
    (editor-handle-key ed '(:tab))
    (multiple-value-bind (frame row) (render-editor-frame ed "=> " 16 :rows 5)
      (check "exact wrap in multiline input reserves only remaining rows"
             (and (= row 2) (<= (count #\Newline frame) 4))))
    (editor-handle-key ed '(:char #\r))
    (check "typing refines the original word and closes the panel"
           (and (not (editor-completions ed)) (search "mapcar" (editor-text ed))))))

(defun run-completion-tests ()
  (let ((*passed* 0) (*failed* 0)
        (*state* (make-shell-state))
        (glish.defcmd:*defcmds* (make-hash-table :test #'equal)))
    ;; The evaluator suite changes the process cwd. Resolve paths against
    ;; this system, independently of test order and the invoking directory.
    (setf (shell-cwd *state*) (namestring (asdf:system-source-directory "glish")))
    (install-commands)
    (test-shell-items)
    (test-lisp-items)
    (test-panel)
    (test-navigation)
    (format t "~&Completion tests: ~D passed, ~D failed~%" *passed* *failed*)
    (zerop *failed*)))
