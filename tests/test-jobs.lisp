;;;; test-jobs.lisp — Unit tests for POSIX job control, background jobs, wait, kill, and history

(in-package #:cl-user)

(defpackage #:glish.test-jobs
  (:use #:cl #:glish.env #:glish.eval #:glish.jobs #:glish.history)
  (:export #:run-jobs-tests))

(in-package #:glish.test-jobs)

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

(defun eval-capture (cmd state)
  (let ((out (make-string-output-stream))
        (err (make-string-output-stream)))
    (let ((*pipe-output-stream* out)
          (*pipe-error-stream* err))
      (let ((rc (eval-string cmd state)))
        (values rc (get-output-stream-string out) (get-output-stream-string err))))))

(defun run-jobs-tests ()
  (setf *pass-count* 0 *fail-count* 0)
  (glish.posix:load-posix-shim)
  (format t "~&=== glish Job Control & History Tests ===~%")

  ;; 1. Background job registration, $!, jobs, and wait
  (let ((st (make-shell-state)))
    (multiple-value-bind (rc out err) (eval-capture "/bin/sleep 0.15 &" st)
      (declare (ignore out err))
      (check "background sleep returns 0 immediately" (= rc 0))
      (check "$! populated with positive PID" (and (shell-last-bg-pid st)
                                                   (> (shell-last-bg-pid st) 0)))
      (check "job registered in job table" (= (length (list-jobs)) 1)))
    (multiple-value-bind (rc out err) (eval-capture "jobs -l" st)
      (declare (ignore err))
      (check "jobs -l lists running sleep"
             (and (= rc 0) (search "sleep" out) (search "Running" out))))
    (multiple-value-bind (rc out err) (eval-capture "wait %1" st)
      (declare (ignore out err))
      (check "wait %1 succeeds with exit 0" (= rc 0))
      (check "job table empty after wait" (null (list-jobs)))))

  ;; 2. Background job termination via kill %1 + wait
  (let ((st (make-shell-state)))
    (eval-capture "/bin/sleep 10 &" st)
    (check "sleep 10 job registered" (= (length (list-jobs)) 1))
    (multiple-value-bind (rc out err) (eval-capture "kill -KILL %1" st)
      (declare (ignore out err))
      (check "kill -KILL %1 succeeds" (= rc 0)))
    (multiple-value-bind (rc out err) (eval-capture "wait %1" st)
      (declare (ignore out err))
      (check "wait after SIGKILL returns 137" (= rc (+ 128 glish.posix:+sigkill+)))
      (check "job table pruned after wait" (null (list-jobs)))))

  ;; 3. Stopped job state transition via SIGTSTP/SIGSTOP + bg resume + kill
  (let ((st (make-shell-state)))
    (eval-capture "/bin/sleep 10 &" st)
    (let ((j (first (list-jobs))))
      (check "job starts :running" (eq (job-status j) :running))
      (glish.posix:send-signal (- (job-pgid j)) glish.posix:+sigtstp+)
      (sleep 0.05)
      (reap-jobs)
      (check "reap-jobs detects :stopped" (eq (job-status j) :stopped))
      (multiple-value-bind (rc out err) (eval-capture "bg %1" st)
        (declare (ignore out err))
        (check "bg %1 resumes job to :running" (and (= rc 0) (eq (job-status j) :running))))
      (eval-capture "kill -KILL %1 && wait %1" st)
      (check "cleaned up resumed job" (null (list-jobs)))))

  ;; 4. Shared persistent S-expression history
  (let ((hist-path (format nil "/tmp/glish-test-history-~D.sexp" (glish.posix:get-pid))))
    (unwind-protect
         (let ((h1 (load-history hist-path)))
           (append-history h1 "git status" :cwd "/tmp" :rc 0)
           (append-history h1 "git status" :cwd "/tmp" :rc 0) ; consecutive dup ignored
           (append-history h1 " secret-cmd" :cwd "/tmp" :rc 0) ; leading space ignored
           (append-history h1 "git diff --stat" :cwd "/tmp" :rc 0)
           (append-history h1 "λ(+ 1 2)" :cwd "/tmp" :rc 0)
           (check "dedup + ignorespace leaves 3 entries" (= (length (history-entries h1)) 3))
           ;; Reload from disk in fresh store (simulates sibling shell!)
           (let ((h2 (load-history hist-path)))
             (check "reloaded history has 3 entries" (= (length (history-entries h2)) 3))
             (multiple-value-bind (e idx) (search-history-prefix h2 "git ")
               (check "prefix search finds most recent git cmd"
                      (and e (= idx 1) (string= (history-entry-cmd e) "git diff --stat"))))
             (multiple-value-bind (e idx) (search-history-substring h2 "STATUS")
               (declare (ignore idx))
               (check "case-insensitive substring search works"
                      (and e (string= (history-entry-cmd e) "git status"))))
             (multiple-value-bind (e idx) (search-history-prefix h2 "λ(")
               (declare (ignore idx))
               (check "UTF-8 λ entry round-trips cleanly"
                      (and e (string= (history-entry-cmd e) "λ(+ 1 2)"))))))
      (ignore-errors (delete-file hist-path))))

  (format t "Job & History tests: ~D passed, ~D failed~%" *pass-count* *fail-count*)
  (zerop *fail-count*))

(unless (member :glish-running-master-suite *features*)
  (unless (run-jobs-tests)
    (sb-ext:exit :code 1)))
