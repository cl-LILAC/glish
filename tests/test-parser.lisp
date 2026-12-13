;;;; test-parser.lisp — Unit tests for glish lexer, AST, and quasiquote ,( / λ( parser

(in-package #:cl-user)

(unless (find-package '#:glish.parser)
  (load (merge-pathnames "../lisp/package.lisp" *load-truename*))
  (load (merge-pathnames "../lisp/ast.lisp" *load-truename*))
  (load (merge-pathnames "../lisp/lexer.lisp" *load-truename*))
  (load (merge-pathnames "../lisp/parser.lisp" *load-truename*)))

(defpackage #:glish.test-parser
  (:use #:cl #:glish.ast #:glish.parser)
  (:export #:run-parser-tests))

(in-package #:glish.test-parser)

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

(defun run-parser-tests ()
  (setf *pass-count* 0 *fail-count* 0)
  (format t "~&=== glish Lexer & Parser Tests ===~%")

  ;; 1. Blank / comments
  (check "empty input returns NIL" (null (parse-input "")))
  (check "comment-only returns NIL" (null (parse-input "   # just a comment\n")))

  ;; 2. Comma-safety (CRITICAL: commas NOT followed by ( or @( are plain shell text!)
  (let ((ast (parse-input "mount -o rw,noatime /dev/sda1 /mnt")))
    (check "mount -o rw,noatime parses as simple-command" (simple-command-node-p ast))
    (check "rw,noatime stays single literal-part"
           (let ((parts (word-parts (third (cmd-words ast)))))
             (and (= (length parts) 1)
                  (literal-part-p (first parts))
                  (string= (part-text (first parts)) "rw,noatime")))))

  (let ((ast (parse-input "gcc -Wl,-rpath,/usr/local/lib main.c")))
    (check "gcc -Wl,-rpath,/usr/local/lib stays literal"
           (let ((parts (word-parts (second (cmd-words ast)))))
             (and (= (length parts) 1)
                  (literal-part-p (first parts))
                  (string= (part-text (first parts)) "-Wl,-rpath,/usr/local/lib")))))

  ;; 3. Quasiquote ,( ... ) == λ( ... ) equivalence
  (let ((a1 (parse-input ",(+ 1 2)"))
        (a2 (parse-input "λ(+ 1 2)")))
    (check "top-level ,(...) is lisp-statement-node" (lisp-statement-node-p a1))
    (check "top-level λ(...) is lisp-statement-node" (lisp-statement-node-p a2))
    (check ",(...) and λ(...) produce identical lisp-source"
           (and (string= (lisp-source a1) "(+ 1 2)")
                (string= (lisp-source a2) "(+ 1 2)"))))

  ;; 4. Quasiquote splice ,@( ... ) == λ@( ... )
  (let ((a1 (parse-input "ls ,@(files \"*.lisp\")"))
        (a2 (parse-input "ls λ@(files \"*.lisp\")")))
    (check "ls ,@(files) has lisp-splice-part"
           (let ((p (first (word-parts (second (cmd-words a1))))))
             (and (lisp-splice-part-p p)
                  (string= (lisp-source p) "(files \"*.lisp\")"))))
    (check "ls λ@(files) matches ,@(files)"
           (let ((p (first (word-parts (second (cmd-words a2))))))
             (and (lisp-splice-part-p p)
                  (string= (lisp-source p) "(files \"*.lisp\")")))))

  ;; 5. Tricky nested Lisp syntax inside ,(...)
  (let ((ast (parse-input (format nil ",(list #\\( #\\) \"str with ) paren\" |sym)| #| nested #| ) |# comment |# ; line ) comment~% 42)"))))
    (check "nested Lisp chars/strings/comments/bar-symbols balance cleanly"
           (and (lisp-statement-node-p ast)
                (search "42)" (lisp-source ast)))))

  ;; 6. Hybrid pipeline + redirections on Lisp statement
  (let ((ast (parse-input ",(files \"*.lisp\") | grep foo > out.txt 2>&1")))
    (check "hybrid pipeline has 2 stages"
           (and (pipeline-node-p ast)
                (= (length (pipeline-commands ast)) 2)
                (lisp-statement-node-p (first (pipeline-commands ast)))
                (simple-command-node-p (second (pipeline-commands ast)))
                (= (length (cmd-redirects (second (pipeline-commands ast)))) 2))))

  (let ((ast (parse-input "λ(+ 1 2) > sum.txt")))
    (check "lisp-statement-node captures trailing redirect"
           (and (lisp-statement-node-p ast)
                (= (length (lisp-redirects ast)) 1)
                (eq (redirect-op (first (lisp-redirects ast))) :out))))

  ;; 7. Bash subshell vs Lisp distinction
  (let ((ast (parse-input "(cd build && make)")))
    (check "(cd build && make) is subshell-node" (subshell-node-p ast))
    (check "subshell body is and-or-node :and"
           (and (and-or-node-p (subshell-body ast))
                (eq (and-or-op (subshell-body ast)) :and))))

  ;; 8. Parameter expansions & ANSI-C quoting
  (let ((ast (parse-input "echo ${FOO:-bar} ${#FOO} ${P##*/} $'a\\nb'")))
    (check "parameter expansion ops parsed"
           (let ((w1 (first (word-parts (second (cmd-words ast)))))
                 (w2 (first (word-parts (third (cmd-words ast)))))
                 (w3 (first (word-parts (fourth (cmd-words ast)))))
                 (w4 (first (word-parts (fifth (cmd-words ast))))))
             (and (var-ref-part-p w1) (eq (var-op w1) :default-nonempty)
                  (var-ref-part-p w2) (eq (var-op w2) :length)
                  (var-ref-part-p w3) (eq (var-op w3) :strip-prefix-greedy)
                  (ansi-c-quoted-part-p w4) (string= (part-text w4) (format nil "a~%b"))))))

  ;; 9. Command substitution $(...)
  (let ((ast (parse-input "echo \"hi $(echo nested)\"")))
    (check "cmd-subst inside double quotes parsed recursively"
           (let* ((dq (first (word-parts (second (cmd-words ast)))))
                  (cs (second (part-parts dq))))
             (and (double-quoted-part-p dq)
                  (cmd-subst-part-p cs)
                  (simple-command-node-p (cmd-subst-ast cs))))))

  ;; 10. Compound commands: if, for, while, case, function
  (check "if/elif/else/fi"
         (let ((ast (parse-input "if true; then echo 1; elif false; then echo 2; else echo 3; fi")))
           (and (if-node-p ast) (= (length (if-clauses ast)) 2) (not (null (if-else ast))))))
  (check "for loop"
         (let ((ast (parse-input "for x in a b c; do echo $x; done")))
           (and (for-node-p ast) (string= (for-var ast) "x") (= (length (for-words ast)) 3))))
  (check "while & until"
         (and (while-node-p (parse-input "while true; do break; done"))
              (while-until-p (parse-input "until false; do break; done"))))
  (check "case statement"
         (let ((ast (parse-input "case $x in a|b) echo ab;; *) echo other;; esac")))
           (and (case-node-p ast) (= (length (case-items ast)) 2))))
  (check "POSIX & keyword function defs"
         (and (function-def-node-p (parse-input "foo() { echo hi; }"))
              (function-def-node-p (parse-input "function bar { echo hi; }"))))

  ;; 11. Heredoc
  (let ((ast (parse-input "cat <<'END'
hello world
END")))
    (check "heredoc body attached to redirect-node"
           (and (simple-command-node-p ast)
                (= (length (cmd-redirects ast)) 1)
                (eq (redirect-op (first (cmd-redirects ast))) :heredoc-quoted)
                (string= (redirect-target (first (cmd-redirects ast))) (format nil "hello world~%")))))

  ;; 12. Incomplete input conditions (critical for M2 multiline editor!)
  (flet ((check-incomplete (label input expected-reason)
           (check label
                  (handler-case
                      (progn (parse-input input) nil)
                    (incomplete-input-error (e)
                      (eq (incomplete-input-reason e) expected-reason))))))
    (check-incomplete "unclosed single quote" "echo 'hello" :unclosed-quote)
    (check-incomplete "unclosed double quote" "echo \"hello" :unclosed-quote)
    (check-incomplete "unclosed Lisp ,(...)" ",(+ 1 (* 2 3)" :unclosed-lisp)
    (check-incomplete "unclosed Lisp λ(...)" "λ(defun foo (x)" :unclosed-lisp)
    (check-incomplete "trailing pipe" "ls -la |" :trailing-pipe)
    (check-incomplete "trailing &&" "true &&" :trailing-operator)
    (check-incomplete "unclosed if" "if true; then echo hi" :unclosed-block)
    (check-incomplete "unclosed subshell" "(cd /tmp" :unclosed-paren)
    (check-incomplete "unclosed heredoc" (format nil "cat <<EOF~%hello") :unclosed-heredoc))

  (format t "Parser tests: ~D passed, ~D failed~%" *pass-count* *fail-count*)
  (zerop *fail-count*))

(unless (member :glish-running-master-suite *features*)
  (unless (run-parser-tests)
    (sb-ext:exit :code 1)))
