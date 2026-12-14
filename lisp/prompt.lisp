;;;; prompt.lisp — Composable CL prompt segments, Generix CADR Mono ligature themes, RPROMPT, and PS1 fallback

(in-package #:glish.prompt)

(defconstant +lambda-char+   (code-char #x03BB)) ; λ
(defconstant +pl-right-sep+  (code-char #xE0B0)) ;  (included in Generix CADR Mono)
(defconstant +pl-left-sep+   (code-char #xE0B2)) ;  (included in Generix CADR Mono)
(defconstant +pl-branch+     (code-char #xE0A0)) ;  (included in Generix CADR Mono)
(defconstant +bullet-char+   (code-char #x25CF)) ; ●
(defconstant +check-char+    (code-char #x2713)) ; ✓
(defconstant +cross-char+    (code-char #x2717)) ; ✗

(defvar *prompt-theme* :lilac
  "Active prompt theme: :LILAC (default, Generix CADR Mono ligatures), :POWERLINE, or :MINIMAL.")

(defvar *prompt-segments* '(:jobs :cwd :git :exit-code :duration :vi-mode :mode)
  "Ordered list of segment keywords rendered in the left prompt.")

(defvar *rprompt-segments* '(:clock :host :sbcl-heap)
  "Ordered list of segment keywords rendered in the right-hand prompt (RPROMPT).")

(defvar *last-command-duration-ms* 0
  "Duration of the previous interactive command in milliseconds.")

(defvar *use-ps1-fallback-p* t
  "When T and the shell variable PS1 is set, render PS1 instead of *PROMPT-SEGMENTS*.")

(defvar *segment-registry* (make-hash-table :test #'eq)
  "Registry mapping segment keyword -> (lambda (ctx) -> (values text fg bg) or NIL).")

(defun available-prompt-themes ()
  '(:lilac :powerline :minimal))

(defmacro define-prompt-segment (name (ctx-var) &body body)
  "Register a reusable prompt segment NAME.
BODY should return NIL (hidden) or (values text &optional fg-sgr bg-sgr)."
  `(setf (gethash ,name *segment-registry*)
         (lambda (,ctx-var)
           (declare (ignorable ,ctx-var))
           ,@body)))

(defun use-prompt-theme (theme)
  "Switch the active prompt theme (:LILAC, :POWERLINE, or :MINIMAL)."
  (unless (member theme (available-prompt-themes))
    (error "Unknown prompt theme ~S (available: ~{~S~^, ~})" theme (available-prompt-themes)))
  (setf *prompt-theme* theme)
  (case theme
    (:lilac
     (setf *prompt-segments* '(:jobs :cwd :git :exit-code :duration :vi-mode :mode)
           *rprompt-segments* '(:clock :host :sbcl-heap)))
    (:powerline
     (setf *prompt-segments* '(:jobs :cwd :git :exit-code :duration :vi-mode :mode)
           *rprompt-segments* '(:clock :host :sbcl-heap)))
    (:minimal
     (setf *prompt-segments* '(:cwd :exit-code :mode)
           *rprompt-segments* '(:git :clock))))
  theme)

;;; Fast path shortening (fish-style: ~/r/l/glish)

(defun shorten-cwd (cwd home &key (max-len 36))
  (let* ((disp (if (and home (> (length home) 0)
                        (>= (length cwd) (length home))
                        (string= cwd home :end1 (length home))
                        (or (= (length cwd) (length home))
                            (char= (char cwd (length home)) #\/)))
                   (concatenate 'string "~" (subseq cwd (length home)))
                   cwd)))
    (when (<= (length disp) max-len)
      (return-from shorten-cwd disp))
    ;; Fish-style: abbreviate intermediate path segments to 1 char (or 2 for dotfiles)
    (let ((segs nil)
          (start 0)
          (len (length disp)))
      (loop for i from 0 below len
            when (char= (char disp i) #\/)
              do (push (subseq disp start i) segs)
                 (setf start (1+ i)))
      (push (subseq disp start) segs)
      (let* ((ordered (nreverse segs))
             (n (length ordered)))
        (if (<= n 2)
            disp
            (with-output-to-string (out)
              (loop for seg in ordered
                    for idx from 0
                    do (when (> idx 0) (write-char #\/ out))
                       (cond
                         ((or (zerop idx) (= idx (1- n)) (<= (length seg) 1))
                          (write-string seg out))
                         ((and (char= (char seg 0) #\.) (>= (length seg) 2))
                          (write-string (subseq seg 0 2) out))
                         (t
                          (write-char (char seg 0) out))))))))))

;;; Fast bounded Git branch + dirty detector (cached per cwd for 1.5s)

(defvar *git-cache* (make-hash-table :test #'equal)) ; cwd -> (universal-ms branch dirty-p)

(defun find-git-dir (cwd)
  "Walk upward from CWD looking for a .git directory or file. Returns pathname string or NIL."
  (let ((dir (string-right-trim "/" (or cwd ""))))
    (loop repeat 20
          do (let* ((cand (if (zerop (length dir)) "/.git" (concatenate 'string dir "/.git")))
                    (st (handler-case (sb-posix:stat cand) (error () nil))))
               (when st
                 (return-from find-git-dir (values cand (if (zerop (length dir)) "/" dir)))))
             (let ((slash (position #\/ dir :from-end t)))
               (if (and slash (> slash 0))
                   (setf dir (subseq dir 0 slash))
                   (return nil))))))

(defun read-git-branch-fast (git-path)
  "Read branch name directly from .git/HEAD without spawning a process."
  (let* ((st (handler-case (sb-posix:stat git-path) (error () nil)))
         (git-dir
           (cond
             ((and st (sb-posix:s-isdir (sb-posix:stat-mode st))) git-path)
             (st
              ;; Worktree/submodule .git file: "gitdir: <path>"
              (handler-case
                  (with-open-file (in git-path :direction :input)
                    (let ((line (string-trim '(#\Space #\Tab #\Return #\Newline) (or (read-line in nil "") ""))))
                      (when (and (>= (length line) 8) (string= line "gitdir: " :end1 8))
                        (let ((target (subseq line 8)))
                          (if (and (> (length target) 0) (char= (char target 0) #\/))
                              target
                              (let ((base (subseq git-path 0 (or (position #\/ git-path :from-end t) 0))))
                                (concatenate 'string base "/" target)))))))
                (error () nil)))
             (t nil))))
    (when git-dir
      (handler-case
          (with-open-file (in (concatenate 'string git-dir "/HEAD") :direction :input)
            (let ((line (string-trim '(#\Space #\Tab #\Return #\Newline) (or (read-line in nil "") ""))))
              (cond
                ((and (>= (length line) 16) (string= line "ref: refs/heads/" :end1 16))
                 (subseq line 16))
                ((>= (length line) 7)
                 (subseq line 0 7))
                (t nil))))
        (error () nil)))))

(defun git-dirty-bounded-p (repo-root &key (timeout-ms 120))
  "Check git dirty state with a strict wall-clock cap so huge repos never lag the prompt."
  (handler-case
      (multiple-value-bind (rfd wfd) (glish.posix:make-pipe :cloexec-p t)
        (let ((pid nil)
              (dirty-p nil))
          (unwind-protect
               (progn
                 (setf pid (glish.posix:spawn-process
                            (list "git" "-C" repo-root "status" "--porcelain" "-uno")
                            :cwd repo-root
                            :fd-actions (list (list :dup2 wfd 1)
                                              (list :open 2 "/dev/null" :write-trunc #o666))
                            :search-path-p t
                            :reset-signals-p t))
                 (glish.posix:fd-close wfd)
                 (setf wfd nil)
                 (let ((mask (glish.posix:poll-fds rfd -1 timeout-ms)))
                   (if (not (zerop (logand mask 1)))
                       (let ((chunk (glish.posix:fd-read-bytes rfd 64)))
                         (setf dirty-p (> (length chunk) 0)))
                       ;; Timed out: kill bounded probe
                       (ignore-errors (glish.posix:send-signal pid glish.posix:+sigkill+))))
                 (glish.posix:fd-close rfd)
                 (setf rfd nil))
            (when wfd (ignore-errors (glish.posix:fd-close wfd)))
            (when rfd (ignore-errors (glish.posix:fd-close rfd)))
            (when pid (ignore-errors (glish.posix:wait-pid pid))))
          dirty-p))
    (error () nil)))

(defun git-info-for-cwd (cwd)
  "Return (values branch dirty-p) for CWD, cached briefly for snappy redraws."
  (let* ((now-ms (truncate (* 1000 (get-internal-real-time)) internal-time-units-per-second))
         (cached (gethash cwd *git-cache*)))
    (when (and cached (< (- now-ms (first cached)) 1500))
      (return-from git-info-for-cwd (values (second cached) (third cached))))
    (multiple-value-bind (git-path root) (find-git-dir cwd)
      (if (null git-path)
          (progn
            (setf (gethash cwd *git-cache*) (list now-ms nil nil))
            (values nil nil))
          (let* ((branch (read-git-branch-fast git-path))
                 (dirty-p (and branch (git-dirty-bounded-p root))))
            (setf (gethash cwd *git-cache*) (list now-ms branch dirty-p))
            (values branch dirty-p))))))

;;; Built-in segments

(defun hostname-short ()
  (let ((h (or (ignore-errors (sb-unix:unix-gethostname))
               (glish.posix:shell-getenv "HOSTNAME")
               "localhost")))
    (let ((dot (position #\. h)))
      (if dot (subseq h 0 dot) h))))

(define-prompt-segment :jobs (ctx)
  (let ((n (or (getf ctx :jobs-count) 0)))
    (when (> n 0)
      (values (format nil "[~D]" n) "1;33" "43"))))

(define-prompt-segment :cwd (ctx)
  (let* ((state (getf ctx :state))
         (cwd (if state (glish.env:shell-cwd state) (glish.posix:shell-getcwd)))
         (home (or (and state (glish.env:shell-var state "HOME"))
                   (glish.posix:shell-getenv "HOME"))))
    (values (shorten-cwd cwd home) "1;36" "44")))

(define-prompt-segment :git (ctx)
  (let* ((state (getf ctx :state))
         (cwd (if state (glish.env:shell-cwd state) (glish.posix:shell-getcwd))))
    (multiple-value-bind (branch dirty-p) (git-info-for-cwd cwd)
      (when branch
        (let ((text (if (eq (getf ctx :theme) :powerline)
                        (format nil "~C ~A~:[~;~C~]" +pl-branch+ branch dirty-p +bullet-char+)
                        (format nil "~A~:[~;~C~]" branch dirty-p +bullet-char+))))
          (values text (if dirty-p "33" "32") (if dirty-p "43" "42")))))))

(define-prompt-segment :exit-code (ctx)
  (let* ((state (getf ctx :state))
         (rc (if state (glish.env:shell-last-status state) 0)))
    (unless (zerop rc)
      (values (format nil "~C~D" +cross-char+ rc) "1;31" "41"))))

(define-prompt-segment :duration (ctx)
  (let ((ms (or (getf ctx :duration-ms) *last-command-duration-ms* 0)))
    (when (>= ms 2000)
      (values (if (>= ms 60000)
                  (format nil "~Dm~Ds" (floor ms 60000) (floor (mod ms 60000) 1000))
                  (format nil "~,1Fs" (/ ms 1000.0)))
              "33" "100"))))

(define-prompt-segment :vi-mode (ctx)
  (let ((tag (getf ctx :vi-tag)))
    (when tag
      (values tag "90" "100"))))

(define-prompt-segment :mode (ctx)
  ;; Uses Generix CADR Mono ligatures: => and λ=>
  (if (getf ctx :lisp-mode-p)
      (values (format nil "~C=>" +lambda-char+) "1;35" "45")
      (values "=>" "1;32" "42")))

(define-prompt-segment :clock (ctx)
  (declare (ignore ctx))
  (multiple-value-bind (sec min hour) (get-decoded-time)
    (declare (ignore sec))
    (values (format nil "~2,'0D:~2,'0D" hour min) "90" "100")))

(define-prompt-segment :host (ctx)
  (declare (ignore ctx))
  (values (hostname-short) "36" "44"))

(define-prompt-segment :sbcl-heap (ctx)
  (declare (ignore ctx))
  (let ((mb (max 1 (round (/ (sb-kernel:dynamic-usage) (* 1024.0 1024.0))))))
    (values (format nil "~DM" mb) "35" "45")))

;;; Bash PS1 fallback renderer

(defun render-ps1 (ps1 state)
  "Render a POSIX/Bash PS1 prompt string supporting \\u, \\h, \\H, \\w, \\W, \\$, \\t, \\T, \\n, \\e, \\[\\]."
  (let* ((cwd (if state (glish.env:shell-cwd state) (glish.posix:shell-getcwd)))
         (home (or (and state (glish.env:shell-var state "HOME"))
                   (glish.posix:shell-getenv "HOME")
                   ""))
         (user (or (and state (glish.env:shell-var state "USER"))
                   (glish.posix:shell-getenv "USER")
                   "user"))
         (host-full (or (ignore-errors (sb-unix:unix-gethostname)) "localhost"))
         (host-short (hostname-short))
         (euid (ignore-errors (sb-posix:geteuid)))
         (len (length ps1))
         (i 0))
    (with-output-to-string (out)
      (loop while (< i len)
            do (let ((c (char ps1 i)))
                 (if (and (char= c #\\) (< (1+ i) len))
                     (let ((n (char ps1 (1+ i))))
                       (incf i 2)
                       (case n
                         (#\u (write-string user out))
                         (#\h (write-string host-short out))
                         (#\H (write-string host-full out))
                         (#\w (write-string (shorten-cwd cwd home :max-len 256) out))
                         (#\W (let ((slash (position #\/ cwd :from-end t)))
                                (write-string (if (and slash (< (1+ slash) (length cwd)))
                                                  (subseq cwd (1+ slash))
                                                  cwd)
                                              out)))
                         (#\$ (write-char (if (eql euid 0) #\# #\$) out))
                         (#\n (terpri out))
                         (#\r (write-char #\Return out))
                         (#\e (write-char (code-char 27) out))
                         (#\[ nil)
                         (#\] nil)
                         (#\\ (write-char #\\ out))
                         ((#\t #\T)
                          (multiple-value-bind (sec min hour) (get-decoded-time)
                            (let ((h (if (char= n #\T)
                                         (let ((h12 (mod hour 12))) (if (zerop h12) 12 h12))
                                         hour)))
                              (format out "~2,'0D:~2,'0D:~2,'0D" h min sec))))
                         (otherwise
                          (write-char #\\ out)
                          (write-char n out))))
                     (progn
                       (write-char c out)
                       (incf i))))))))

;;; Segment collection & theme rendering

(defun evaluate-segments (segment-names ctx)
  (let ((items nil))
    (dolist (seg segment-names)
      (let ((fn (cond ((functionp seg) seg)
                      ((keywordp seg) (gethash seg *segment-registry*))
                      (t nil))))
        (when fn
          (multiple-value-bind (text fg bg)
              (handler-case (funcall fn ctx) (error () (values nil nil nil)))
            (when (and (stringp text) (> (length text) 0))
              (push (list seg text (or fg "0") (or bg "100")) items))))))
    (nreverse items)))

(defun bg-to-fg-sgr (bg-code)
  "Convert an ANSI 4x/10x background code string into matching 3x/9x foreground code for Powerline triangles."
  (cond
    ((string= bg-code "40") "30")
    ((string= bg-code "41") "31")
    ((string= bg-code "42") "32")
    ((string= bg-code "43") "33")
    ((string= bg-code "44") "34")
    ((string= bg-code "45") "35")
    ((string= bg-code "46") "36")
    ((string= bg-code "47") "37")
    ((string= bg-code "100") "90")
    (t "37")))

(defun render-segments-lilac (items side)
  "Render segments using Generix CADR Mono :: and => ligatures (no Nerd Font needed)."
  (let ((esc (code-char 27)))
    (with-output-to-string (out)
      (loop for item in items
            for idx from 0
            do (destructuring-bind (seg text fg bg) item
                 (declare (ignore bg))
                 (when (> idx 0)
                   (if (and (eq side :left) (eq seg :mode))
                       (write-char #\Space out)
                       (format out " ~C[90m::~C[0m " esc esc)))
                 (format out "~C[~Am~A~C[0m" esc fg text esc)))
      (when (eq side :left)
        (write-char #\Space out)))))

(defun render-segments-powerline (items side)
  "Render segments using Powerline arrows (included in Generix CADR Mono)."
  (let ((esc (code-char 27)))
    (with-output-to-string (out)
      (if (eq side :left)
          (progn
            (loop for rest on items
                  for item = (first rest)
                  for next = (second rest)
                  do (destructuring-bind (seg text fg bg) item
                       (declare (ignore seg fg))
                       (format out "~C[1;30;~Am ~A ~C[0m" esc bg text esc)
                       (if next
                           (format out "~C[~A;~Am~C~C[0m" esc (bg-to-fg-sgr bg) (fourth next) +pl-right-sep+ esc)
                           (format out "~C[~Am~C~C[0m" esc (bg-to-fg-sgr bg) +pl-right-sep+ esc))))
            (write-char #\Space out))
          ;; Right-hand powerline segments
          (loop for item in items
                for idx from 0
                for prev-bg = nil then (fourth (nth (1- idx) items))
                do (destructuring-bind (seg text fg bg) item
                     (declare (ignore seg fg))
                     (if prev-bg
                         (format out "~C[~A;~Am~C~C[0m" esc (bg-to-fg-sgr bg) prev-bg +pl-left-sep+ esc)
                         (format out "~C[~Am~C~C[0m" esc (bg-to-fg-sgr bg) +pl-left-sep+ esc))
                     (format out "~C[1;30;~Am ~A ~C[0m" esc bg text esc)))))))

(defun render-segments-minimal (items side)
  (let ((esc (code-char 27)))
    (with-output-to-string (out)
      (loop for item in items
            for idx from 0
            do (destructuring-bind (seg text fg bg) item
                 (declare (ignore seg bg))
                 (when (> idx 0) (write-char #\Space out))
                 (format out "~C[~Am~A~C[0m" esc fg text esc)))
      (when (eq side :left)
        (write-char #\Space out)))))

(defun render-prompt (state &key lisp-mode-p vi-tag (jobs-count 0) (duration-ms *last-command-duration-ms*))
  "Render the left prompt using PS1 fallback (if set) or composable *PROMPT-SEGMENTS*."
  (when (and *use-ps1-fallback-p* state)
    (multiple-value-bind (ps1 present-p) (glish.env:shell-var state "PS1")
      (when (and present-p (> (length ps1) 0))
        (return-from render-prompt (render-ps1 ps1 state)))))
  (let* ((ctx (list :state state
                    :theme *prompt-theme*
                    :lisp-mode-p lisp-mode-p
                    :vi-tag vi-tag
                    :jobs-count jobs-count
                    :duration-ms duration-ms))
         (items (evaluate-segments *prompt-segments* ctx)))
    (case *prompt-theme*
      (:powerline (render-segments-powerline items :left))
      (:minimal   (render-segments-minimal items :left))
      (otherwise  (render-segments-lilac items :left)))))

(defun render-rprompt (state &key lisp-mode-p vi-tag (jobs-count 0) (duration-ms *last-command-duration-ms*))
  "Render the right-hand prompt (RPROMPT) string, or NIL if disabled/empty."
  (when (or (null *rprompt-segments*)
            (and *use-ps1-fallback-p* state
                 (multiple-value-bind (ps1 present-p) (glish.env:shell-var state "PS1")
                   (and present-p (> (length ps1) 0)))))
    (return-from render-rprompt nil))
  (let* ((ctx (list :state state
                    :theme *prompt-theme*
                    :lisp-mode-p lisp-mode-p
                    :vi-tag vi-tag
                    :jobs-count jobs-count
                    :duration-ms duration-ms))
         (items (evaluate-segments *rprompt-segments* ctx)))
    (when items
      (case *prompt-theme*
        (:powerline (render-segments-powerline items :right))
        (:minimal   (render-segments-minimal items :right))
        (otherwise  (render-segments-lilac items :right))))))
