;;;; test-eval.lisp — Evaluator, Bash-parity, quasiquote ,( / λ(, hybrid pipeline, and bash-source tests

(in-package #:cl-user)

(defpackage #:glish.test-eval
  (:use #:cl #:glish.env #:glish.eval #:glish.builtins)
  (:export #:run-eval-tests))

(in-package #:glish.test-eval)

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

(defun eval-capture (cmd &optional (state (make-shell-state)))
  "Run CMD in STATE, returning (values exit-code stdout stderr)."
  (let ((out (make-string-output-stream))
        (err (make-string-output-stream)))
    (let ((*pipe-output-stream* out)
          (*pipe-error-stream* err))
      (let ((rc (handler-case
                    (eval-string cmd state)
                  (shell-exit-signal (sig) (shell-exit-signal-code sig)))))
        (values rc
                (get-output-stream-string out)
                (get-output-stream-string err))))))

(defun run-bash-capture (cmd)
  "Run CMD in real /bin/bash for parity comparison."
  (multiple-value-bind (rfd wfd) (glish.posix:make-pipe :cloexec-p t)
    (let ((pid nil)
          (out ""))
      (unwind-protect
           (progn
             (setf pid (glish.posix:spawn-process
                        (list "/bin/bash" "-c" cmd)
                        :fd-actions (list (list :dup2 wfd 1))
                        :search-path-p nil))
             (glish.posix:fd-close wfd)
             (setf wfd nil)
             (setf out (glish.posix:fd-read-all-string rfd))
             (glish.posix:fd-close rfd)
             (setf rfd nil))
        (when wfd (ignore-errors (glish.posix:fd-close wfd)))
        (when rfd (ignore-errors (glish.posix:fd-close rfd))))
      (let ((wr (glish.posix:wait-pid pid)))
        (values (glish.posix:wait-result-code wr) out)))))

(defun check-bash-parity (label cmd)
  (multiple-value-bind (grc gout gerr) (eval-capture cmd)
    (declare (ignore gerr))
    (multiple-value-bind (brc bout) (run-bash-capture cmd)
      (if (and (= grc brc) (string= gout bout))
          (incf *pass-count*)
          (progn
            (incf *fail-count*)
            (format *error-output*
                    "  PARITY FAIL (~A):~%    cmd:   ~S~%    glish: rc=~D out=~S~%    bash:  rc=~D out=~S~%"
                    label cmd grc gout brc bout))))))

(defun run-eval-tests ()
  (setf *pass-count* 0 *fail-count* 0)
  (glish.posix:load-posix-shim)
  (format t "~&=== glish Evaluator & Hybrid Pipeline Tests ===~%")

  ;; 1. Bash parity tests (core 80/20 constructs)
  (check-bash-parity "simple echo" "echo hello world")
  (check-bash-parity "printf octal ANSI SGR" "printf '\\033[1;32m[OK]\\033[0m\\n'")
  (check-bash-parity "comma literal args" "echo mount -o rw,noatime -Wl,-rpath,/lib")
  (check-bash-parity "quotes & escapes" "echo 'a b' \"c d\" e\\ f")
  (check-bash-parity "vars & defaults" "X=hello; echo $X ${X:-fallback} ${UNSET:-fallback} ${#X}")
  (check-bash-parity "prefix/suffix strip" "P=/usr/local/bin/glish; echo ${P#*/} ${P##*/} ${P%/*} ${P%%/*}")
  (check-bash-parity "cmd substitution" "echo \"val=$(echo 42)\"")
  (check-bash-parity "and/or short-circuit" "true && echo yes || echo no; false && echo no || echo fallback")
  (check-bash-parity "external pipeline" "printf 'cherry\\napple\\nbanana\\n' | /usr/bin/sort | /usr/bin/head -n 2")
  (check-bash-parity "pipeline negation" "! false; echo $?")
  (check-bash-parity "subshell isolation" "X=outer; (X=inner; echo $X); echo $X")
  (check-bash-parity "if/elif/else" "X=2; if [ \"$X\" = 1 ]; then echo one; elif [ \"$X\" = 2 ]; then echo two; else echo other; fi")
  (check-bash-parity "for loop" "for w in alpha beta gamma; do echo \"item:$w\"; done")
  (check-bash-parity "while loop & break" "X=a; while [ \"$X\" != aaa ]; do echo $X; X=\"${X}a\"; done")
  (check-bash-parity "case glob" "for v in foo.lisp bar.c baz.txt; do case $v in *.lisp) echo CL;; *.c) echo C;; *) echo OTHER;; esac; done")
  (check-bash-parity "shell function + local" "X=global; f() { local X=local; echo $1:$X; }; f hi; echo $X")
  (check-bash-parity "herestring" "/usr/bin/tr a-z A-Z <<< 'hello glish'")
  (check-bash-parity "heredoc" "/usr/bin/cat <<'EOF'
line1 $NOT_EXPANDED
line2
EOF")

  ;; 2. Quasiquote Lisp surface: ,( ... ) and λ( ... ) and ,@( ... ) and λ@( ... )
  (multiple-value-bind (rc out) (eval-capture ",(+ 20 22)")
    (check "top-level ,(expr) rc" (= rc 0))
    (check "top-level ,(expr) out" (string= out (format nil "42~%"))))

  (multiple-value-bind (rc out) (eval-capture "λ(+ 20 22)")
    (check "top-level λ(expr) rc" (= rc 0))
    (check "top-level λ(expr) out" (string= out (format nil "42~%"))))

  (multiple-value-bind (rc out) (eval-capture "echo result=,(+ 10 5) alt=λ(* 3 5)")
    (check "inline ,( ) and λ( ) rc" (= rc 0))
    (check "inline ,( ) and λ( ) out" (string= out (format nil "result=15 alt=15~%"))))

  (multiple-value-bind (rc out) (eval-capture "printf '[%s]' ,@(list \"one word\" \"two words\")")
    (check "splice ,@(list) preserves spaces without word-splitting"
           (and (= rc 0) (string= out "[one word][two words]"))))

  (multiple-value-bind (rc out) (eval-capture "printf '[%s]' λ@(list \"a b\" \"c\")")
    (check "splice λ@(list) matches ,@(list)"
           (and (= rc 0) (string= out "[a b][c]"))))

  ;; 3. Hybrid Byte / CLOS Pipelines
  ;; 3a. Lisp -> Lisp (live objects, zero text serialization!)
  (multiple-value-bind (rc out)
      (eval-capture ",(list (cons :a 1) (cons :b 2) (cons :c 3)) | ,(remove-if-not (lambda (p) (> (cdr p) 1)) *pipe-input*) | ,(mapcar #'car *pipe-input*)")
    (check "hybrid Lisp -> Lisp passes live cons cells"
           (and (= rc 0) (string= out (format nil "B~%C~%")))))

  ;; 3b. Lisp -> External
  (multiple-value-bind (rc out)
      (eval-capture "λ(list \"zebra\" \"apple\" \"mango\") | /usr/bin/sort | /usr/bin/head -n 2")
    (check "hybrid Lisp -> External pipeline"
           (and (= rc 0) (string= out (format nil "apple~%mango~%")))))

  ;; 3c. External -> Lisp
  (multiple-value-bind (rc out)
      (eval-capture "/usr/bin/printf '1\\n2\\n3\\n4\\n5\\n' | ,(reduce #'+ (mapcar #'parse-integer (lines)))")
    (check "hybrid External -> Lisp pipeline"
           (and (= rc 0) (string= out (format nil "15~%")))))

  ;; 3d. External -> Lisp -> External
  (multiple-value-bind (rc out)
      (eval-capture "/usr/bin/printf 'foo.c\\nbar.lisp\\nbaz.lisp\\n' | ,(where (lambda (s) (search \".lisp\" s))) | /usr/bin/wc -l")
    (check "hybrid External -> Lisp -> External"
           (and (= rc 0) (string= (string-trim '(#\Space #\Tab #\Newline) out) "2"))))

  ;; 4. Globbing & Redirections in temp dir
  (let* ((tmp-dir (format nil "/tmp/glish-test-eval-~D" (glish.posix:get-pid)))
         (st (make-shell-state)))
    (unwind-protect
         (progn
           (ensure-directories-exist (concatenate 'string tmp-dir "/"))
           (with-open-file (f (concatenate 'string tmp-dir "/a.lisp") :direction :output :if-exists :supersede)
             (write-line "a" f))
           (with-open-file (f (concatenate 'string tmp-dir "/b.lisp") :direction :output :if-exists :supersede)
             (write-line "b" f))
           (with-open-file (f (concatenate 'string tmp-dir "/c.txt") :direction :output :if-exists :supersede)
             (write-line "c" f))
           (eval-capture (format nil "cd ~A" tmp-dir) st)
           (multiple-value-bind (rc out) (eval-capture "echo *.lisp" st)
             (check "glob *.lisp" (and (= rc 0) (string= out (format nil "a.lisp b.lisp~%")))))
           (multiple-value-bind (rc out) (eval-capture "echo '*.lisp'" st)
             (check "quoted glob not expanded" (and (= rc 0) (string= out (format nil "*.lisp~%")))))
           ;; File redirect from Lisp statement
           (eval-capture ",(+ 100 23) > sum.txt" st)
           (multiple-value-bind (rc out) (eval-capture "/usr/bin/cat sum.txt" st)
             (check "Lisp statement redirect > sum.txt"
                    (and (= rc 0) (string= out (format nil "123~%")))))
           ;; bash-source test (exports var, unsets var, changes directory)
           (let ((script-path (concatenate 'string tmp-dir "/env.sh")))
             (with-open-file (f script-path :direction :output :if-exists :supersede)
               (format f "export GLISH_FROM_BASH=\"hello from bash\"~%mkdir -p ~A/sub~%cd ~A/sub~%"
                       tmp-dir tmp-dir))
             (multiple-value-bind (rc out)
                 (eval-capture (format nil "bash-source ~A && echo \"$GLISH_FROM_BASH|$PWD\"" script-path) st)
               (check "bash-source imports env + cwd"
                      (and (= rc 0)
                           (string= out (format nil "hello from bash|~A/sub~%" tmp-dir)))))))
      (ignore-errors
        (glish.posix:shell-chdir "/tmp")
        (let ((pid (glish.posix:spawn-process (list "/bin/rm" "-rf" tmp-dir) :search-path-p nil)))
          (glish.posix:wait-pid pid)))))

  (format t "Eval tests: ~D passed, ~D failed~%" *pass-count* *fail-count*)
  (zerop *fail-count*))

(when (find-package '#:glish.test-eval)
  (unless (member :glish-running-master-suite *features*)
    (unless (run-eval-tests)
      (sb-ext:exit :code 1))))
