;;;; jobs.lisp — POSIX interactive job control (process groups, TTY handoff, fg/bg/jobs/wait)

(in-package #:glish.jobs)

(defvar *interactive-p* nil
  "T when glish is running interactively attached to a controlling TTY.")

(defvar *shell-pgid* 0
  "Process group ID of the glish shell itself.")

(defvar *tty-fd* 0
  "File descriptor of the controlling terminal (default stdin = 0).")

(defstruct job
  (id         0        :type integer)
  (pgid       0        :type integer)
  (pids       nil      :type list)
  (alive-pids nil      :type list)
  (command    ""       :type string)
  (status     :running :type keyword) ; :running, :stopped, :done
  (exit-code  nil)
  (notified-p nil))

(defvar *jobs* nil
  "Active and recently completed jobs, ordered by registration (most recent first).")

(defvar *next-job-id* 1)

(defun init-interactive-job-control (&optional (tty-fd 0))
  "Initialize POSIX job control if TTY-FD is a terminal. Returns T if interactive."
  (setf *tty-fd* tty-fd)
  (unless (glish.posix:isa-tty-p tty-fd)
    (setf *interactive-p* nil)
    (return-from init-interactive-job-control nil))
  (glish.posix:setup-interactive-signals)
  (let ((pid (glish.posix:get-pid)))
    (ignore-errors (glish.posix:set-pgid pid pid))
    (setf *shell-pgid* (glish.posix:get-pgrp))
    (ignore-errors (glish.posix:tc-set-pgrp tty-fd *shell-pgid*))
    (setf *interactive-p* t)
    t))

(defun reclaim-tty ()
  (when (and *interactive-p* (> *shell-pgid* 0))
    (ignore-errors (glish.posix:tc-set-pgrp *tty-fd* *shell-pgid*))))

(defun give-tty-to (pgid)
  (when (and *interactive-p* (> pgid 0))
    (ignore-errors (glish.posix:tc-set-pgrp *tty-fd* pgid))))

(defun list-jobs ()
  "Return jobs sorted by ascending job ID."
  (sort (copy-list *jobs*) #'< :key #'job-id))

(defun allocate-job-id ()
  (if (null *jobs*)
      (setf *next-job-id* 1)
      (let ((max-id (reduce #'max *jobs* :key #'job-id :initial-value 0)))
        (setf *next-job-id* (1+ max-id)))))

(defun register-job (pgid pids command &key (status :running))
  "Add a new job to the job table and return it."
  (let* ((id (allocate-job-id))
         (j (make-job :id id
                      :pgid pgid
                      :pids (copy-list pids)
                      :alive-pids (copy-list pids)
                      :command (or command "")
                      :status status)))
    (push j *jobs*)
    j))

(defun remove-job (job)
  (setf *jobs* (delete job *jobs*))
  (when (null *jobs*)
    (setf *next-job-id* 1))
  t)

(defun find-job (spec)
  "Resolve job specifier: NIL / \"%%\" / \"%+\" (most recent), integer N, \"%N\", or prefix string."
  (cond
    ((null spec) (first *jobs*))
    ((job-p spec) spec)
    ((integerp spec)
     (or (find spec *jobs* :key #'job-id)
         (find spec *jobs* :key #'job-pgid)))
    ((stringp spec)
     (let ((s (if (and (> (length spec) 0) (char= (char spec 0) #\%))
                  (subseq spec 1)
                  spec)))
       (cond
         ((or (string= s "") (string= s "%") (string= s "+"))
          (first *jobs*))
         ((string= s "-")
          (or (second *jobs*) (first *jobs*)))
         ((every #'digit-char-p s)
          (let ((n (parse-integer s)))
            (or (find n *jobs* :key #'job-id)
                (find n *jobs* :key #'job-pgid))))
         (t
          (find-if (lambda (j)
                     (let ((cmd (job-command j)))
                       (and (>= (length cmd) (length s))
                            (string= cmd s :end1 (length s)))))
                   *jobs*)))))
    (t nil)))

(defun find-job-by-pid (pid)
  (find-if (lambda (j) (member pid (job-pids j))) *jobs*))

(defun decode-wait-exit-code (wr)
  (case (glish.posix:wait-result-kind wr)
    (:exited   (glish.posix:wait-result-code wr))
    (:signaled (+ 128 (glish.posix:wait-result-code wr)))
    (:stopped  (+ 128 (glish.posix:wait-result-code wr)))
    (otherwise 0)))

(defun apply-wait-result-to-job (j wr)
  (let ((pid (glish.posix:wait-result-pid wr))
        (kind (glish.posix:wait-result-kind wr))
        (code (glish.posix:wait-result-code wr)))
    (case kind
      ((:exited :signaled)
       (setf (job-alive-pids j) (delete pid (job-alive-pids j)))
       (when (eql pid (car (last (job-pids j))))
         (setf (job-exit-code j) (decode-wait-exit-code wr)))
       (when (null (job-alive-pids j))
         (setf (job-status j) :done)
         (unless (job-exit-code j)
           (setf (job-exit-code j) (decode-wait-exit-code wr)))))
      (:stopped
       (setf (job-status j) :stopped
             (job-exit-code j) (+ 128 code)))
      (:continued
       (setf (job-status j) :running)))))

(defun reap-jobs ()
  "Non-blockingly reap any state changes on background/stopped child processes."
  (loop
    (let ((wr (handler-case
                  (glish.posix:wait-pid -1 :nohang-p t :untraced-p t :continued-p t)
                (glish.posix:posix-error () nil))))
      (when (or (null wr)
                (eq (glish.posix:wait-result-kind wr) :none)
                (zerop (glish.posix:wait-result-pid wr)))
        (return))
      (let ((j (find-job-by-pid (glish.posix:wait-result-pid wr))))
        (when j
          (apply-wait-result-to-job j wr))))))

(defun notify-completed-jobs (&optional (stream *error-output*))
  "Reap jobs, report newly finished background jobs, and prune them from the job table."
  (reap-jobs)
  (let ((done-jobs nil))
    (dolist (j (list-jobs))
      (when (eq (job-status j) :done)
        (unless (job-notified-p j)
          (format stream "[~D]+ Done (~D)   ~A~%"
                  (job-id j) (or (job-exit-code j) 0) (job-command j))
          (setf (job-notified-p j) t))
        (push j done-jobs)))
    (dolist (j done-jobs)
      (remove-job j))
    (when done-jobs
      (finish-output stream))
    done-jobs))

(defun wait-for-foreground-job (pgid pids command &key job pipefail-p (err-stream *error-output*))
  "Give TTY to PGID, wait for PIDS (handling Ctrl-Z stops), and always reclaim the TTY.
Returns integer exit code."
  (give-tty-to pgid)
  (let ((remaining (copy-list (if job (job-alive-pids job) pids)))
        (statuses (make-hash-table))
        (stopped-sig nil))
    (unwind-protect
         (loop while remaining
               do (let* ((target (first remaining))
                         (wr (handler-case
                                 (glish.posix:wait-pid target :untraced-p t)
                               (glish.posix:posix-error () nil))))
                    (if (null wr)
                        (setf remaining (rest remaining))
                        (let ((kind (glish.posix:wait-result-kind wr))
                              (code (glish.posix:wait-result-code wr)))
                          (cond
                            ((eq kind :stopped)
                             (setf stopped-sig code)
                             (return))
                            ((member kind '(:exited :signaled))
                             (setf (gethash target statuses) (decode-wait-exit-code wr))
                             (setf remaining (delete target remaining)))
                            (t
                             (setf remaining (rest remaining))))))))
      (reclaim-tty))
    (cond
      (stopped-sig
       (let ((j (or job (register-job pgid pids command :status :stopped))))
         (setf (job-status j) :stopped
               (job-alive-pids j) remaining
               (job-exit-code j) (+ 128 stopped-sig)
               (job-notified-p j) nil)
         (format err-stream "~&[~D]+ Stopped   ~A~%" (job-id j) (job-command j))
         (finish-output err-stream)
         (+ 128 stopped-sig)))
      (t
       (when job
         (remove-job job))
       (let* ((ordered-codes (loop for p in pids
                                   collect (or (gethash p statuses) 0))))
         (if pipefail-p
             (or (find-if-not #'zerop ordered-codes :from-end t) 0)
             (or (car (last ordered-codes)) 0)))))))

(defun continue-job-foreground (spec &key (err-stream *error-output*))
  "Bring stopped or background job SPEC to the foreground."
  (let ((j (find-job spec)))
    (unless j
      (format err-stream "glish: fg: ~A: no such job~%" (or spec "current"))
      (return-from continue-job-foreground 1))
    (format err-stream "~A~%" (job-command j))
    (finish-output err-stream)
    (setf (job-status j) :running)
    (give-tty-to (job-pgid j))
    (ignore-errors (glish.posix:send-signal (- (job-pgid j)) glish.posix:+sigcont+))
    (wait-for-foreground-job (job-pgid j) (job-pids j) (job-command j)
                             :job j :err-stream err-stream)))

(defun continue-job-background (spec &key (err-stream *error-output*))
  "Resume stopped job SPEC in the background."
  (let ((j (find-job spec)))
    (unless j
      (format err-stream "glish: bg: ~A: no such job~%" (or spec "current"))
      (return-from continue-job-background 1))
    (setf (job-status j) :running)
    (ignore-errors (glish.posix:send-signal (- (job-pgid j)) glish.posix:+sigcont+))
    (format err-stream "[~D]+ ~A &~%" (job-id j) (job-command j))
    (finish-output err-stream)
    0))

(defun wait-for-job-spec (spec)
  "Wait for job/pid SPEC (or all active jobs if SPEC is NIL) and return its exit code."
  (reap-jobs)
  (cond
    ((null spec)
     (let ((rc 0))
       (dolist (j (list-jobs))
         (when (eq (job-status j) :running)
           (dolist (pid (copy-list (job-alive-pids j)))
             (handler-case
                 (let ((wr (glish.posix:wait-pid pid)))
                   (apply-wait-result-to-job j wr))
               (glish.posix:posix-error () nil))))
         (when (eq (job-status j) :done)
           (setf rc (or (job-exit-code j) 0))
           (remove-job j)))
       rc))
    (t
     (let ((j (find-job spec)))
       (cond
         (j
          (dolist (pid (copy-list (job-alive-pids j)))
            (handler-case
                (let ((wr (glish.posix:wait-pid pid)))
                  (apply-wait-result-to-job j wr))
              (glish.posix:posix-error () nil)))
          (let ((rc (or (job-exit-code j) 0)))
            (when (eq (job-status j) :done)
              (remove-job j))
            rc))
         ((and (stringp spec) (every #'digit-char-p spec))
          (let ((pid (parse-integer spec)))
            (handler-case
                (decode-wait-exit-code (glish.posix:wait-pid pid))
              (glish.posix:posix-error () 127))))
         (t 127))))))

(defun kill-job-spec (spec sig)
  "Send SIG to job %N (its entire process group) or raw PID."
  (let ((j (and (stringp spec) (> (length spec) 0) (char= (char spec 0) #\%)
                (find-job spec))))
    (cond
      (j
       (glish.posix:send-signal (- (job-pgid j)) sig)
       0)
      ((and (stringp spec) (every #'digit-char-p spec))
       (glish.posix:send-signal (parse-integer spec) sig)
       0)
      (t 1))))
