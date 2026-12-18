;;;; run-tests.lisp — Master test runner for glish

(require :asdf)

(pushnew :glish-running-master-suite *features*)

(let* ((root (make-pathname :name nil :type nil
                            :defaults (merge-pathnames "../" *load-truename*)))
       (asd (merge-pathnames "glish.asd" root)))
  (asdf:load-asd asd)
  (asdf:load-system "glish"))

(glish.posix:load-posix-shim)

(let ((results nil))
  (flet ((run-suite (rel-path fn-pkg fn-name)
           (sb-ext:gc :full t)
           (let ((path (merge-pathnames rel-path *load-truename*)))
             (load path)
             (let* ((pkg (find-package fn-pkg))
                    (sym (and pkg (find-symbol fn-name pkg))))
               (if (and sym (fboundp sym))
                   (push (cons rel-path (funcall sym)) results)
                   ;; Self-running file that didn't exit(1)
                   (push (cons rel-path t) results))))))
    (run-suite "test-spawn.lisp"    "GLISH.TEST-SPAWN"    "RUN-SPAWN-TESTS")
    (run-suite "test-parser.lisp"   "GLISH.TEST-PARSER"   "RUN-PARSER-TESTS")
    (run-suite "test-eval.lisp"     "GLISH.TEST-EVAL"     "RUN-EVAL-TESTS")
    (run-suite "test-jobs.lisp"     "GLISH.TEST-JOBS"     "RUN-JOBS-TESTS")
    (run-suite "test-editor.lisp"   "GLISH.TEST-EDITOR"   "RUN-EDITOR-TESTS")
    (run-suite "test-completion.lisp" "GLISH.TEST-COMPLETION" "RUN-COMPLETION-TESTS")
    (run-suite "test-polish.lisp"   "GLISH.TEST-POLISH"   "RUN-POLISH-TESTS")
    (run-suite "test-defcmd.lisp"   "GLISH.TEST-DEFCMD"   "RUN-DEFCMD-TESTS")
    (run-suite "test-restarts.lisp" "GLISH.TEST-RESTARTS" "RUN-RESTARTS-TESTS")
    (run-suite "test-perf.lisp"     "GLISH.TEST-PERF"     "RUN-PERF-TESTS")
    (run-suite "test-side2.lisp"    "GLISH.TEST-SIDE2"    "RUN-SIDE2-TESTS"))
  (let ((failed (remove-if #'cdr results)))
    (format t "~&~%=== glish Master Suite Summary ===~%")
    (dolist (r (nreverse results))
      (format t "  ~A: ~A~%" (car r) (if (cdr r) "PASS" "FAIL")))
    (when failed
      (sb-ext:exit :code 1))))
