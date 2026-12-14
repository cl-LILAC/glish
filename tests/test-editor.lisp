;;;; test-editor.lisp — Unit tests for key decoding, pure-CL multi-line editor, completion, and syntax highlighting

(in-package #:cl-user)

(defpackage #:glish.test-editor
  (:use #:cl #:glish.editor #:glish.complete #:glish.history #:glish.env)
  (:export #:run-editor-tests))

(in-package #:glish.test-editor)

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

(defun bytes (&rest vals)
  (make-array (length vals) :element-type '(unsigned-byte 8) :initial-contents vals))

(defun str->bytes (s)
  (sb-ext:string-to-octets s :external-format :utf-8))

(defun type-string (ed s)
  (loop for ch across s
        do (editor-handle-key ed (list :char ch))))

(defun run-editor-tests ()
  (setf *pass-count* 0 *fail-count* 0)
  (format t "~&=== glish Line Editor & Completion Tests ===~%")

  ;; 1. Key decoder: UTF-8, ANSI arrows, Kitty Keyboard Protocol, bracketed paste
  (check "decode ASCII char" (equal (decode-key-bytes (str->bytes "a")) '(:char #\a)))
  (check "decode UTF-8 λ" (equal (decode-key-bytes (str->bytes "λ")) (list :char (code-char #x03BB))))
  (check "decode CSI Up arrow" (equal (decode-key-bytes (bytes 27 91 65)) '(:up)))
  (check "decode Ctrl+Right" (equal (decode-key-bytes (str->bytes (format nil "~C[1;5C" (code-char 27)))) '(:ctrl-right)))
  (check "decode Kitty Alt+L (CSI 108;3u)"
         (equal (decode-key-bytes (str->bytes (format nil "~C[108;3u" (code-char 27)))) '(:alt #\l)))
  (check "decode Kitty Shift+Enter (CSI 13;2u)"
         (equal (decode-key-bytes (str->bytes (format nil "~C[13;2u" (code-char 27)))) '(:shift-enter)))
  (check "decode Kitty Ctrl+R (CSI 114;5u)"
         (equal (decode-key-bytes (str->bytes (format nil "~C[114;5u" (code-char 27)))) '(:ctrl #\r)))
  (check "decode bracketed paste"
         (equal (decode-key-bytes (str->bytes (format nil "~C[200~~hello~%world~C[201~~" (code-char 27) (code-char 27))))
                (list :paste (format nil "hello~%world"))))

  ;; 2. Signature glish shortcuts: Alt+L inserts λ(, Alt+M toggles λ> REPL mode
  (let ((ed (make-editor-state :shell-state (make-shell-state))))
    (editor-handle-key ed '(:alt #\l))
    (type-string ed "+ 1 2)")
    (check "Alt+L inserts λ(" (string= (editor-text ed) "λ(+ 1 2)"))
    (editor-handle-key ed '(:enter))
    (check "complete λ(+ 1 2) submits" (and (editor-done-p ed) (string= (editor-result ed) "λ(+ 1 2)"))))

  ;; 3. Auto-multiline continuation on incomplete Lisp & incomplete shell
  (let ((ed (make-editor-state :shell-state (make-shell-state))))
    (editor-handle-key ed '(:alt #\l))
    (type-string ed "+ 1")
    (editor-handle-key ed '(:enter))
    (check "unclosed λ(+ 1 continues to multiline instead of submitting"
           (and (not (editor-done-p ed))
                (find #\Newline (editor-text ed))))
    (type-string ed "2)")
    (editor-handle-key ed '(:enter))
    (check "closing paren then submits" (editor-done-p ed)))

  (let ((ed (make-editor-state :shell-state (make-shell-state))))
    (type-string ed "if true; then")
    (editor-handle-key ed '(:enter))
    (check "unclosed if continues to multiline" (not (editor-done-p ed)))
    (type-string ed "echo hi; fi")
    (editor-handle-key ed '(:enter))
    (check "closed if submits" (editor-done-p ed)))

  ;; 4. Toggleable pure λ> REPL mode
  (let ((ed (make-editor-state :shell-state (make-shell-state))))
    (editor-handle-key ed '(:alt #\m))
    (check "Alt+M enables λ> lisp-mode-p" (editor-lisp-mode-p ed))
    (type-string ed "(+ 10")
    (editor-handle-key ed '(:enter))
    (check "λ> mode auto-continues unclosed paren" (not (editor-done-p ed)))
    (type-string ed " 32)")
    (editor-handle-key ed '(:enter))
    (check "λ> mode submits once balanced" (editor-done-p ed)))

  ;; 5. Emacs editing + kill/yank + autosuggestion + Ctrl-R
  (let ((hist (make-history-store :file-path nil))
        (st (make-shell-state)))
    (append-history hist "echo alpha beta" :cwd "/tmp" :rc 0)
    (append-history hist "echo gamma delta" :cwd "/tmp" :rc 0)
    (let ((ed (make-editor-state :history hist :shell-state st)))
      (type-string ed "echo g")
      (check "inline ghost autosuggestion matches latest prefix"
             (string= (editor-suggestion ed) "amma delta"))
      (editor-handle-key ed '(:right))
      (check "Right arrow at EOL accepts autosuggestion"
             (string= (editor-text ed) "echo gamma delta"))
      (editor-handle-key ed '(:ctrl #\a))
      (editor-handle-key ed '(:ctrl #\k))
      (check "Ctrl-A Ctrl-K kills line" (string= (editor-text ed) ""))
      (editor-handle-key ed '(:ctrl #\y))
      (check "Ctrl-Y yanks killed text" (string= (editor-text ed) "echo gamma delta")))
    ;; Ctrl-R reverse incremental search
    (let ((ed (make-editor-state :history hist :shell-state st)))
      (editor-handle-key ed '(:ctrl #\r))
      (type-string ed "alpha")
      (editor-handle-key ed '(:enter))
      (check "Ctrl-R accepts matching history command"
             (string= (editor-text ed) "echo alpha beta"))))

  ;; 6. Vi mode (Insert -> Esc Normal -> motions/dw/dd/u -> Insert)
  (let ((ed (make-editor-state :mode :vi :shell-state (make-shell-state))))
    (type-string ed "one two three")
    (editor-handle-key ed '(:escape))
    (check "Esc enters Vi :normal mode" (eq (editor-vi-state ed) :normal))
    (editor-handle-key ed '(:char #\0))
    (editor-handle-key ed '(:char #\w))
    (editor-handle-key ed '(:char #\d))
    (editor-handle-key ed '(:char #\w))
    (check "Vi 0 w dw deletes second word" (string= (editor-text ed) "one three"))
    (editor-handle-key ed '(:char #\u))
    (check "Vi u undoes deletion" (string= (editor-text ed) "one two three"))
    (editor-handle-key ed '(:alt #\l))
    (check "Alt+L in Vi normal drops into insert with λ("
           (and (eq (editor-vi-state ed) :insert)
                (search "λ(" (editor-text ed)))))

  ;; 7. Context-aware completion: Lisp symbols, builtins, $vars, paths
  (let ((st (make-shell-state)))
    (set-shell-var st "GLISH_UNIQUE_TEST_VAR" "123")
    (let ((r1 (complete-input "λ(write-for-p" 13 st)))
      (check "Lisp completion finds write-for-pipe"
             (and (eq (completion-kind r1) :lisp)
                  (member "write-for-pipe" (completion-candidates r1) :test #'string=))))
    (let ((r2 (complete-input "bash-sour" 9 st)))
      (check "Command completion finds bash-source builtin"
             (and (eq (completion-kind r2) :command)
                  (member "bash-source" (completion-candidates r2) :test #'string=))))
    (let ((r3 (complete-input "echo $GLISH_UNIQUE_" 19 st)))
      (check "Variable completion finds $GLISH_UNIQUE_TEST_VAR"
             (and (eq (completion-kind r3) :var)
                  (member "$GLISH_UNIQUE_TEST_VAR" (completion-candidates r3) :test #'string=))))
    (let ((r4 (complete-input "ls /tmp" 7 st)))
      (check "Path completion returns :path kind" (eq (completion-kind r4) :path))))

  ;; 8. Matching paren + Syntax highlighting + ANSI frame render
  (check "find-matching-paren pairs nested parens"
         (equal (find-matching-paren "λ(+ (* 2 3) 4)" 14) '(1 . 13)))
  (let* ((st (make-shell-state))
         (spans (highlight-spans "echo \"hi\" | λ(+ 1 2)" st)))
    (check "highlight-spans tags command-ok, string, operator, lisp-delim"
           (and (find :command-ok spans :key #'third)
                (find :string spans :key #'third)
                (find :operator spans :key #'third)
                (find :lisp-delim spans :key #'third))))
  (let ((ed (make-editor-state :shell-state (make-shell-state))))
    (type-string ed "echo hello")
    (multiple-value-bind (frame row) (render-editor-frame ed "glish> " 80)
      (check "render-editor-frame produces non-empty ANSI frame at row 0"
             (and (stringp frame) (> (length frame) 10) (= row 0)))))

  (format t "Editor & Completion tests: ~D passed, ~D failed~%" *pass-count* *fail-count*)
  (zerop *fail-count*))

(unless (member :glish-running-master-suite *features*)
  (unless (run-editor-tests)
    (sb-ext:exit :code 1)))
