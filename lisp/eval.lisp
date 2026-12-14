;;;; eval.lisp — Word expansion, globbing, redirections, hybrid byte/CLOS pipelines, and evaluator

(in-package #:glish.eval)

(declaim (ftype (function (string) (or null function)) glish.builtins:find-builtin))

;;; Dynamic I/O & hybrid pipeline specials

(defvar *pipe-input* nil
  "Input for the current Lisp pipeline stage: a Lisp object from an upstream Lisp stage,
a readable character stream from an upstream external stage, or NIL.")

(defvar *pipe-output-stream* nil
  "When non-NIL, overrides *STANDARD-OUTPUT* for builtins and Lisp pipeline stages.")

(defvar *pipe-error-stream* nil
  "When non-NIL, overrides *ERROR-OUTPUT* for builtins and Lisp pipeline stages.")

(defun current-output-stream ()
  (or *pipe-output-stream* *standard-output*))

(defun current-error-stream ()
  (or *pipe-error-stream* *error-output*))

;;; Control-flow conditions

(define-condition shell-exit-signal (condition)
  ((code :initarg :code :initform 0 :reader shell-exit-signal-code)))

(define-condition shell-return-signal (condition)
  ((code :initarg :code :initform 0 :reader shell-return-signal-code)))

(define-condition shell-break-signal (condition)
  ((levels :initarg :levels :initform 1 :reader shell-break-signal-levels)))

(define-condition shell-continue-signal (condition)
  ((levels :initarg :levels :initform 1 :reader shell-continue-signal-levels)))

;;; Generic coercion for hybrid pipelines

(defgeneric write-for-pipe (object stream)
  (:documentation "Serialize OBJECT to STREAM when crossing from a Lisp stage to a byte stream."))

(defmethod write-for-pipe ((object null) stream)
  (declare (ignore stream))
  (values))

(defmethod write-for-pipe ((object string) stream)
  (write-string object stream)
  (when (or (zerop (length object))
            (char/= (char object (1- (length object))) #\Newline))
    (terpri stream)))

(defmethod write-for-pipe ((object pathname) stream)
  (write-line (namestring object) stream))

(defmethod write-for-pipe ((object cons) stream)
  (dolist (item object)
    (write-for-pipe item stream)))

(defmethod write-for-pipe ((object vector) stream)
  (loop for item across object
        do (write-for-pipe item stream)))

(defmethod write-for-pipe ((object t) stream)
  (format stream "~A~%" object))

(defun value->arg-string (value)
  "Coerce a Lisp value into a single shell argv string."
  (cond
    ((null value) "")
    ((stringp value) value)
    ((pathnamep value) (namestring value))
    (t (princ-to-string value))))

;;; Glob pattern matching & filesystem expansion

(defun glob-match-p (pattern text &optional (p-idx 0) (t-idx 0))
  "Match shell glob PATTERN (*, ?, [...], \\) against TEXT."
  (let ((plen (length pattern))
        (tlen (length text)))
    (labels ((match-class (pidx ch)
               ;; pidx points just after '['
               (let ((neg nil)
                     (matched nil)
                     (i pidx))
                 (when (and (< i plen) (member (char pattern i) '(#\! #\^)))
                   (setf neg t)
                   (incf i))
                 (loop while (< i plen)
                       do (let ((c (char pattern i)))
                            (when (and (char= c #\]) (> i (if neg (1+ pidx) pidx)))
                              (return-from match-class
                                (values (if neg (not matched) matched) (1+ i))))
                            (if (and (< (+ i 2) plen)
                                     (char= (char pattern (1+ i)) #\-)
                                     (char/= (char pattern (+ i 2)) #\]))
                                (let ((hi (char pattern (+ i 2))))
                                  (when (and (char<= c ch) (char<= ch hi))
                                    (setf matched t))
                                  (incf i 3))
                                (progn
                                  (when (char= c ch)
                                    (setf matched t))
                                  (incf i)))))
                 ;; Unclosed '[' — treat literally
                 (values nil nil)))
             (rec (p ti-cur)
               (cond
                 ((= p plen) (= ti-cur tlen))
                 ((char= (char pattern p) #\*)
                  ;; Collapse consecutive *
                  (loop while (and (< (1+ p) plen) (char= (char pattern (1+ p)) #\*))
                        do (incf p))
                  (if (= (1+ p) plen)
                      t
                      (loop for k from ti-cur to tlen
                            thereis (rec (1+ p) k))))
                 ((= ti-cur tlen) nil)
                 ((char= (char pattern p) #\?)
                  (rec (1+ p) (1+ ti-cur)))
                 ((char= (char pattern p) #\\)
                  (if (< (1+ p) plen)
                      (and (char= (char pattern (1+ p)) (char text ti-cur))
                           (rec (+ p 2) (1+ ti-cur)))
                      (and (char= #\\ (char text ti-cur))
                           (rec (1+ p) (1+ ti-cur)))))
                 ((char= (char pattern p) #\[)
                  (multiple-value-bind (ok next-p) (match-class (1+ p) (char text ti-cur))
                    (if next-p
                        (and ok (rec next-p (1+ ti-cur)))
                        (and (char= #\[ (char text ti-cur))
                             (rec (1+ p) (1+ ti-cur))))))
                 (t
                  (and (char= (char pattern p) (char text ti-cur))
                       (rec (1+ p) (1+ ti-cur)))))))
      (rec p-idx t-idx))))

(defun has-glob-chars-p (str)
  (loop for c across str
        thereis (or (char= c #\*) (char= c #\?) (char= c #\[))))

(defun split-path-segments (path)
  (let ((segs nil)
        (start 0)
        (len (length path)))
    (loop for i from 0 below len
          when (char= (char path i) #\/)
            do (push (subseq path start i) segs)
               (setf start (1+ i)))
    (push (subseq path start) segs)
    (nreverse segs)))

(defun list-dir-entries (dir-path)
  "List bare entry names in DIR-PATH (excluding . and ..) via sb-posix."
  (let ((dir nil)
        (entries nil))
    (handler-case
        (unwind-protect
             (progn
               (setf dir (sb-posix:opendir dir-path))
               (loop for dirent = (sb-posix:readdir dir)
                     until (sb-alien:null-alien dirent)
                     do (let ((name (sb-posix:dirent-name dirent)))
                          (unless (or (string= name ".") (string= name ".."))
                            (push name entries)))))
          (when dir (sb-posix:closedir dir)))
      (error () nil))
    (sort entries #'string<)))

(defun path-is-dir-p (path)
  (handler-case
      (let ((st (sb-posix:stat path)))
        (sb-posix:s-isdir (sb-posix:stat-mode st)))
    (error () nil)))

(defun join-path (base name)
  (cond
    ((or (null base) (string= base "")) name)
    ((string= base "/") (concatenate 'string "/" name))
    ((char= (char base (1- (length base))) #\/)
     (concatenate 'string base name))
    (t (concatenate 'string base "/" name))))

(defun expand-glob (pattern cwd)
  "Expand shell glob PATTERN relative to CWD. Returns sorted list of matches, or NIL."
  (let* ((abs-p (and (> (length pattern) 0) (char= (char pattern 0) #\/)))
         (raw-segs (split-path-segments pattern))
         (segs (if abs-p (rest raw-segs) raw-segs))
         (trailing-slash-p (and (> (length pattern) 1)
                                (char= (char pattern (1- (length pattern))) #\/)))
         (segs (if trailing-slash-p (butlast segs) segs))
         (results nil))
    (labels ((walk (display-prefix fs-prefix remaining)
               (cond
                 ((null remaining)
                  (when (or (not trailing-slash-p) (path-is-dir-p fs-prefix))
                    (push (if trailing-slash-p
                              (concatenate 'string display-prefix "/")
                              display-prefix)
                          results)))
                 ((string= (first remaining) "")
                  (walk display-prefix fs-prefix (rest remaining)))
                 ((string= (first remaining) "**")
                  ;; Zero directories
                  (walk display-prefix fs-prefix (rest remaining))
                  ;; One or more subdirectories
                  (dolist (entry (list-dir-entries fs-prefix))
                    (unless (char= (char entry 0) #\.)
                      (let ((next-fs (join-path fs-prefix entry))
                            (next-disp (join-path display-prefix entry)))
                        (when (path-is-dir-p next-fs)
                          (walk next-disp next-fs remaining))))))
                 ((not (has-glob-chars-p (first remaining)))
                  (let* ((seg (first remaining))
                         (next-fs (join-path fs-prefix seg))
                         (next-disp (join-path display-prefix seg)))
                    (when (handler-case (progn (sb-posix:lstat next-fs) t) (error () nil))
                      (walk next-disp next-fs (rest remaining)))))
                 (t
                  (let* ((seg (first remaining))
                         (match-dot-p (and (> (length seg) 0) (char= (char seg 0) #\.))))
                    (dolist (entry (list-dir-entries fs-prefix))
                      (when (and (or match-dot-p (char/= (char entry 0) #\.))
                                 (glob-match-p seg entry))
                        (walk (join-path display-prefix entry)
                              (join-path fs-prefix entry)
                              (rest remaining)))))))))
      (if abs-p
          (walk "/" "/" segs)
          (walk "" cwd segs)))
    (sort (delete-duplicates results :test #'string=) #'string<)))

;;; Parameter expansion helpers

(defun strip-prefix-glob (value pat greedy-p)
  (let ((len (length value)))
    (if greedy-p
        (loop for i from len downto 0
              when (glob-match-p pat (subseq value 0 i))
                return (subseq value i)
              finally (return value))
        (loop for i from 0 to len
              when (glob-match-p pat (subseq value 0 i))
                return (subseq value i)
              finally (return value)))))

(defun strip-suffix-glob (value pat greedy-p)
  (let ((len (length value)))
    (if greedy-p
        (loop for i from 0 to len
              when (glob-match-p pat (subseq value i))
                return (subseq value 0 i)
              finally (return value))
        (loop for i from len downto 0
              when (glob-match-p pat (subseq value i))
                return (subseq value 0 i)
              finally (return value)))))

(defun expand-var-ref (part state)
  (let ((name (var-name part))
        (op (var-op part))
        (arg (var-arg part)))
    (multiple-value-bind (val present-p) (shell-var state name)
      (let ((nonempty-p (and present-p (> (length val) 0))))
        (flet ((eval-arg ()
                 (cond
                   ((null arg) "")
                   ((stringp arg) arg)
                   ((word-node-p arg) (expand-word-to-string arg state))
                   (t (princ-to-string arg)))))
          (case op
            ((nil) (or val ""))
            (:length
             (if (or (string= name "@") (string= name "*"))
                 (princ-to-string (length (shell-positional-params state)))
                 (princ-to-string (length (or val "")))))
            (:default (if present-p val (eval-arg)))
            (:default-nonempty (if nonempty-p val (eval-arg)))
            (:assign
             (if present-p
                 val
                 (let ((v (eval-arg)))
                   (set-shell-var state name v)
                   v)))
            (:assign-nonempty
             (if nonempty-p
                 val
                 (let ((v (eval-arg)))
                   (set-shell-var state name v)
                   v)))
            (:alt (if present-p (eval-arg) ""))
            (:alt-nonempty (if nonempty-p (eval-arg) ""))
            (:error
             (if present-p
                 val
                 (error "~A: ~A" name (let ((m (eval-arg))) (if (> (length m) 0) m "parameter not set")))))
            (:error-nonempty
             (if nonempty-p
                 val
                 (error "~A: ~A" name (let ((m (eval-arg))) (if (> (length m) 0) m "parameter null or not set")))))
            (:strip-prefix (strip-prefix-glob (or val "") (eval-arg) nil))
            (:strip-prefix-greedy (strip-prefix-glob (or val "") (eval-arg) t))
            (:strip-suffix (strip-suffix-glob (or val "") (eval-arg) nil))
            (:strip-suffix-greedy (strip-suffix-glob (or val "") (eval-arg) t))
            (otherwise (or val ""))))))))

;;; Common Lisp quasiquote evaluation

(defun eval-lisp-source (source &key (package (find-package '#:glish-user)))
  "Read and evaluate balanced Common Lisp SOURCE string in PACKAGE."
  (let ((*package* (or package (find-package '#:glish-user)))
        (*standard-output* (current-output-stream))
        (*error-output* (current-error-stream)))
    (let ((form (read-from-string source)))
      (eval form))))

;;; Word expansion

(defun expand-tilde (text state)
  (cond
    ((string= text "~")
     (or (shell-var state "HOME") "~"))
    ((and (>= (length text) 2) (char= (char text 0) #\~) (char= (char text 1) #\/))
     (let ((home (shell-var state "HOME")))
       (if home
           (concatenate 'string home (subseq text 1))
           text)))
    (t text)))

(defun eval-cmd-subst (ast state)
  (let* ((sub-state (clone-shell-state state))
         (out (make-string-output-stream))
         (saved-cwd (glish.posix:shell-getcwd)))
    (unwind-protect
         (let ((*shell* sub-state)
               (*pipe-output-stream* out))
           (handler-case
               (eval-ast ast)
             (shell-exit-signal (sig)
               (setf (shell-last-status sub-state) (shell-exit-signal-code sig)))))
      (ignore-errors (glish.posix:shell-chdir saved-cwd)))
    (setf (shell-last-status state) (shell-last-status sub-state))
    (string-right-trim '(#\Newline) (get-output-stream-string out))))

(defun expand-double-quoted (parts state)
  "Expand DOUBLE-QUOTED-PART contents. Returns a list of strings (normally 1, or N for \"$@\")."
  (let ((words (list ""))
        (saw-at-p nil))
    (dolist (p parts)
      (cond
        ((literal-part-p p)
         (setf (car (last words)) (concatenate 'string (car (last words)) (part-text p))))
        ((var-ref-part-p p)
         (if (and (string= (var-name p) "@") (null (var-op p)))
             (let ((params (shell-positional-params state)))
               (setf saw-at-p t)
               (cond
                 ((null params) nil)
                 ((= (length params) 1)
                  (setf (car (last words))
                        (concatenate 'string (car (last words)) (first params))))
                 (t
                  (setf (car (last words))
                        (concatenate 'string (car (last words)) (first params)))
                  (setf words (append words (rest params))))))
             (setf (car (last words))
                   (concatenate 'string (car (last words)) (expand-var-ref p state)))))
        ((cmd-subst-part-p p)
         (setf (car (last words))
               (concatenate 'string (car (last words)) (eval-cmd-subst (cmd-subst-ast p) state))))
        ((lisp-eval-part-p p)
         (setf (car (last words))
               (concatenate 'string (car (last words))
                            (value->arg-string (eval-lisp-source (lisp-source p))))))
        ((lisp-splice-part-p p)
         (let ((val (eval-lisp-source (lisp-source p))))
           (if (and (typep val 'sequence) (not (stringp val)))
               (let ((elems (map 'list #'value->arg-string val)))
                 (when elems
                   (setf (car (last words))
                         (concatenate 'string (car (last words)) (first elems)))
                   (when (rest elems)
                     (setf words (append words (rest elems))))))
               (setf (car (last words))
                     (concatenate 'string (car (last words)) (value->arg-string val))))))))
    (if (and saw-at-p (null (shell-positional-params state))
             (= (length words) 1) (string= (first words) ""))
        nil
        words)))

(defun expand-word-to-string (word state)
  "Expand WORD-NODE into a single string (no globbing or splitting; used for assignments/redirects)."
  (let ((parts (word-parts word))
        (out (make-string-output-stream)))
    (loop for p in parts
          for idx from 0
          do (cond
               ((literal-part-p p)
                (write-string (if (zerop idx)
                                  (expand-tilde (part-text p) state)
                                  (part-text p))
                              out))
               ((single-quoted-part-p p)
                (write-string (part-text p) out))
               ((ansi-c-quoted-part-p p)
                (write-string (part-text p) out))
               ((double-quoted-part-p p)
                (let ((ws (expand-double-quoted (part-parts p) state)))
                  (write-string (format nil "~{~A~^ ~}" ws) out)))
               ((var-ref-part-p p)
                (write-string (expand-var-ref p state) out))
               ((cmd-subst-part-p p)
                (write-string (eval-cmd-subst (cmd-subst-ast p) state) out))
               ((lisp-eval-part-p p)
                (write-string (value->arg-string (eval-lisp-source (lisp-source p))) out))
               ((lisp-splice-part-p p)
                (let ((v (eval-lisp-source (lisp-source p))))
                  (if (and (typep v 'sequence) (not (stringp v)))
                      (write-string (format nil "~{~A~^ ~}" (map 'list #'value->arg-string v)) out)
                      (write-string (value->arg-string v) out))))))
    (get-output-stream-string out)))

(defun expand-word (word state)
  "Expand a WORD-NODE into a list of zero or more argv strings (supports ,@ splicing and globbing)."
  (let* ((parts (word-parts word)))
    ;; Fast path: standalone ,@(...) / λ@(...) splice
    (when (and (= (length parts) 1) (lisp-splice-part-p (first parts)))
      (let ((val (eval-lisp-source (lisp-source (first parts)))))
        (return-from expand-word
          (cond
            ((null val) nil)
            ((and (typep val 'sequence) (not (stringp val)))
             (map 'list #'value->arg-string val))
            (t (list (value->arg-string val)))))))
    ;; Fast path: standalone "$@"
    (when (and (= (length parts) 1) (double-quoted-part-p (first parts)))
      (return-from expand-word (expand-double-quoted (part-parts (first parts)) state)))
    ;; General expansion tracking whether unquoted glob characters or quotes appeared
    (let ((chunks (list (cons "" nil))) ; list of (text . globbable-p)
          (had-quote-or-literal-p nil))
      (flet ((append-text (str glob-p)
               (let ((last-cell (car (last chunks))))
                 (setf (car last-cell) (concatenate 'string (car last-cell) str))
                 (when glob-p (setf (cdr last-cell) t)))))
        (loop for p in parts
              for idx from 0
              do (cond
                   ((literal-part-p p)
                    (setf had-quote-or-literal-p t)
                    (let ((txt (if (zerop idx)
                                   (expand-tilde (part-text p) state)
                                   (part-text p))))
                      (append-text txt (has-glob-chars-p txt))))
                   ((single-quoted-part-p p)
                    (setf had-quote-or-literal-p t)
                    (append-text (part-text p) nil))
                   ((ansi-c-quoted-part-p p)
                    (setf had-quote-or-literal-p t)
                    (append-text (part-text p) nil))
                   ((double-quoted-part-p p)
                    (setf had-quote-or-literal-p t)
                    (let ((ws (expand-double-quoted (part-parts p) state)))
                      (when ws
                        (append-text (first ws) nil)
                        (dolist (extra (rest ws))
                          (setf chunks (append chunks (list (cons extra nil))))))))
                   ((var-ref-part-p p)
                    (let ((val (expand-var-ref p state)))
                      (append-text val (has-glob-chars-p val))))
                   ((cmd-subst-part-p p)
                    (append-text (eval-cmd-subst (cmd-subst-ast p) state) nil))
                   ((lisp-eval-part-p p)
                    (setf had-quote-or-literal-p t)
                    (append-text (value->arg-string (eval-lisp-source (lisp-source p))) nil))
                   ((lisp-splice-part-p p)
                    (let ((val (eval-lisp-source (lisp-source p))))
                      (cond
                        ((null val) nil)
                        ((and (typep val 'sequence) (not (stringp val)))
                         (let ((elems (map 'list #'value->arg-string val)))
                           (when elems
                             (append-text (first elems) nil)
                             (dolist (extra (rest elems))
                               (setf chunks (append chunks (list (cons extra nil))))))))
                        (t (append-text (value->arg-string val) nil))))))))
      (let ((out nil))
        (dolist (cell chunks)
          (destructuring-bind (str . glob-p) cell
            (cond
              ((and (zerop (length str)) (not had-quote-or-literal-p))
               nil) ; POSIX: unquoted empty expansion produces zero argv elements
              ((and glob-p (has-glob-chars-p str))
               (let ((matches (expand-glob str (shell-cwd state))))
                 (if matches
                     (dolist (m matches) (push m out))
                     (push str out))))
              (t (push str out)))))
        (nreverse out)))))

(defun expand-words (words state)
  (loop for w in words
        nconc (expand-word w state)))

;;; Redirection helpers

(defun resolve-path (path state)
  (if (and (> (length path) 0) (char= (char path 0) #\/))
      path
      (join-path (shell-cwd state) path)))

(defun build-external-redirections (redirects state)
  "Translate REDIRECT-NODE list into (values fd-actions cleanup-fds writer-threads)."
  (let ((actions nil)
        (cleanup-fds nil)
        (writers nil))
    (dolist (r redirects)
      (let* ((op (redirect-op r))
             (fd (redirect-fd r))
             (target-raw (redirect-target r))
             (target (cond
                       ((stringp target-raw) target-raw)
                       ((word-node-p target-raw) (expand-word-to-string target-raw state))
                       (t ""))))
        (case op
          (:in
           (push (list :open (or fd 0) (resolve-path target state) :read #o666) actions))
          ((:out :clobber)
           (push (list :open (or fd 1) (resolve-path target state) :write-trunc #o666) actions))
          (:append
           (push (list :open (or fd 1) (resolve-path target state) :write-append #o666) actions))
          (:inout
           (push (list :open (or fd 0) (resolve-path target state) :rdwr #o666) actions))
          (:out-err
           (let ((p (resolve-path target state)))
             (push (list :open 1 p :write-trunc #o666) actions)
             (push (list :dup2 1 2) actions)))
          (:append-err
           (let ((p (resolve-path target state)))
             (push (list :open 1 p :write-append #o666) actions)
             (push (list :dup2 1 2) actions)))
          ((:dup-out :dup-in)
           (let ((dst (or fd (if (eq op :dup-in) 0 1))))
             (if (string= target "-")
                 (push (list :close dst) actions)
                 (let ((src (parse-integer target)))
                   (push (list :dup2 src dst) actions)))))
          ((:herestring :heredoc :heredoc-quoted)
           (let ((content (if (eq op :herestring)
                              (concatenate 'string target (string #\Newline))
                              target)))
             (multiple-value-bind (rfd wfd) (glish.posix:make-pipe :cloexec-p t)
               (push rfd cleanup-fds)
               (push (list :dup2 rfd (or fd 0)) actions)
               (push (cons wfd content) writers)))))))
    (values (nreverse actions) cleanup-fds (nreverse writers))))

(defun start-pipe-writers (writers)
  "Feed each (WFD . STRING) pair and close WFD; uses a background thread to avoid pipe-buffer deadlock."
  (let ((threads nil))
    (dolist (w writers)
      (let ((wfd (car w))
            (str (cdr w)))
        (if (<= (length str) 16384)
            (unwind-protect
                 (when (> (length str) 0)
                   (glish.posix:fd-write-all-string wfd str))
              (ignore-errors (glish.posix:fd-close wfd)))
            (push (sb-thread:make-thread
                   (lambda ()
                     (unwind-protect
                          (glish.posix:fd-write-all-string wfd str)
                       (ignore-errors (glish.posix:fd-close wfd))))
                   :name "glish-pipe-writer")
                  threads))))
    threads))

(defun wait-status-to-exit-code (wr)
  (case (glish.posix:wait-result-kind wr)
    (:exited (glish.posix:wait-result-code wr))
    (:signaled (+ 128 (glish.posix:wait-result-code wr)))
    (:stopped (+ 128 (glish.posix:wait-result-code wr)))
    (otherwise 1)))

(defmacro with-lisp-redirections ((redirects state) &body body)
  "Apply REDIRECT-NODEs around an in-process builtin/Lisp/compound execution."
  (let ((redir-sym (gensym "REDIRS"))
        (state-sym (gensym "STATE"))
        (out-sym (gensym "OUT"))
        (err-sym (gensym "ERR"))
        (in-sym (gensym "IN"))
        (opened-sym (gensym "OPENED")))
    `(let ((,redir-sym ,redirects)
           (,state-sym ,state)
           (,out-sym *pipe-output-stream*)
           (,err-sym *pipe-error-stream*)
           (,in-sym *pipe-input*)
           (,opened-sym nil))
       (unwind-protect
            (progn
              (dolist (r ,redir-sym)
                (let* ((op (redirect-op r))
                       (fd (redirect-fd r))
                       (raw (redirect-target r))
                       (target (cond
                                 ((stringp raw) raw)
                                 ((word-node-p raw) (expand-word-to-string raw ,state-sym))
                                 (t ""))))
                  (case op
                    (:in
                     (let ((s (open (resolve-path target ,state-sym) :direction :input)))
                       (push s ,opened-sym)
                       (setf ,in-sym s)))
                    ((:out :clobber)
                     (let ((s (open (resolve-path target ,state-sym)
                                    :direction :output :if-exists :supersede
                                    :if-does-not-exist :create)))
                       (push s ,opened-sym)
                       (if (eql fd 2) (setf ,err-sym s) (setf ,out-sym s))))
                    (:append
                     (let ((s (open (resolve-path target ,state-sym)
                                    :direction :output :if-exists :append
                                    :if-does-not-exist :create)))
                       (push s ,opened-sym)
                       (if (eql fd 2) (setf ,err-sym s) (setf ,out-sym s))))
                    (:out-err
                     (let ((s (open (resolve-path target ,state-sym)
                                    :direction :output :if-exists :supersede
                                    :if-does-not-exist :create)))
                       (push s ,opened-sym)
                       (setf ,out-sym s ,err-sym s)))
                    (:append-err
                     (let ((s (open (resolve-path target ,state-sym)
                                    :direction :output :if-exists :append
                                    :if-does-not-exist :create)))
                       (push s ,opened-sym)
                       (setf ,out-sym s ,err-sym s)))
                    (:dup-out
                     (cond
                       ((and (eql fd 2) (string= target "1"))
                        (setf ,err-sym (or ,out-sym *standard-output*)))
                       ((and (or (null fd) (eql fd 1)) (string= target "2"))
                        (setf ,out-sym (or ,err-sym *error-output*)))))
                    ((:herestring :heredoc :heredoc-quoted)
                     (let ((content (if (eq op :herestring)
                                        (concatenate 'string target (string #\Newline))
                                        target)))
                       (setf ,in-sym (make-string-input-stream content)))))))
              (let ((*pipe-output-stream* ,out-sym)
                    (*pipe-error-stream* ,err-sym)
                    (*pipe-input* ,in-sym))
                ,@body))
         (dolist (s ,opened-sym)
           (ignore-errors (close s)))))))

;;; Executing a single external command

(defun run-external-command (argv env-overrides redirects state &key stdin-string capture-stdout-p background-p)
  "Spawn external ARGV via glish.posix:spawn-process.
Returns (values exit-code captured-stdout-or-nil)."
  (multiple-value-bind (redir-actions cleanup-fds writers)
      (build-external-redirections redirects state)
    (let ((fd-actions nil)
          (cap-rfd nil)
          (cap-wfd nil)
          (err-rfd nil)
          (err-wfd nil)
          (threads nil)
          (captured nil)
          (need-stdout-capture (and (not background-p)
                                    (or capture-stdout-p (not (null *pipe-output-stream*)))))
          (need-stderr-capture (and (not background-p) (not (null *pipe-error-stream*))))
          (job-ctrl-p (or background-p
                          (and glish.jobs:*interactive-p*
                               (not capture-stdout-p)
                               (null *pipe-output-stream*)))))
      ;; Feed stdin-string if provided (and no explicit stdin redirection overrides fd 0)
      (when stdin-string
        (multiple-value-bind (rfd wfd) (glish.posix:make-pipe :cloexec-p t)
          (push rfd cleanup-fds)
          (push (list :dup2 rfd 0) fd-actions)
          (push (cons wfd stdin-string) writers)))
      ;; Capture stdout into *pipe-output-stream* or return string when requested
      (when need-stdout-capture
        (multiple-value-bind (rfd wfd) (glish.posix:make-pipe :cloexec-p t)
          (setf cap-rfd rfd cap-wfd wfd)
          (push (list :dup2 wfd 1) fd-actions)))
      ;; Capture stderr into *pipe-error-stream* when redirected in-process
      (when need-stderr-capture
        (multiple-value-bind (rfd wfd) (glish.posix:make-pipe :cloexec-p t)
          (setf err-rfd rfd err-wfd wfd)
          (push (list :dup2 wfd 2) fd-actions)))
      ;; Stage-local redirections apply last so explicit >file / 2>&1 win
      (setf fd-actions (append (nreverse fd-actions) redir-actions))
      (unwind-protect
           (handler-case
               (let* ((env (exported-env-list state env-overrides))
                      (pid (glish.posix:spawn-process
                            argv
                            :env env
                            :cwd (shell-cwd state)
                            :pgid 0
                            :set-pgid-p job-ctrl-p
                            :fd-actions fd-actions
                            :search-path-p t
                            :reset-signals-p t)))
                 ;; Close parent's copies of child-bound fds immediately
                 (dolist (fd cleanup-fds) (ignore-errors (glish.posix:fd-close fd)))
                 (setf cleanup-fds nil)
                 (when cap-wfd (ignore-errors (glish.posix:fd-close cap-wfd)) (setf cap-wfd nil))
                 (when err-wfd (ignore-errors (glish.posix:fd-close err-wfd)) (setf err-wfd nil))
                 ;; Feed stdin writers
                 (setf threads (start-pipe-writers writers))
                 (setf writers nil)
                 (when background-p
                   (let* ((cmd-str (format nil "~{~A~^ ~}" argv))
                          (j (glish.jobs:register-job pid (list pid) cmd-str :status :running)))
                     (setf (shell-last-bg-pid state) pid)
                     (when glish.jobs:*interactive-p*
                       (format (current-error-stream) "[~D] ~D~%" (glish.jobs:job-id j) pid)
                       (finish-output (current-error-stream)))
                     (return-from run-external-command (values 0 nil))))
                 ;; Drain stderr concurrently if both stdout and stderr are captured
                 (let ((err-thread nil))
                   (when err-rfd
                     (let ((efd err-rfd)
                           (estream *pipe-error-stream*))
                       (setf err-rfd nil)
                       (setf err-thread
                             (sb-thread:make-thread
                              (lambda ()
                                (unwind-protect
                                     (let ((s (glish.posix:fd-read-all-string efd)))
                                       (when (> (length s) 0)
                                         (write-string s estream)))
                                  (ignore-errors (glish.posix:fd-close efd))))
                              :name "glish-err-reader"))))
                   (when cap-rfd
                     (unwind-protect
                          (setf captured (glish.posix:fd-read-all-string cap-rfd))
                       (ignore-errors (glish.posix:fd-close cap-rfd))
                       (setf cap-rfd nil))
                     (when (and *pipe-output-stream* (not capture-stdout-p) (> (length captured) 0))
                       (write-string captured *pipe-output-stream*)))
                   (when err-thread (sb-thread:join-thread err-thread)))
                 (dolist (th threads) (sb-thread:join-thread th))
                 (let ((code (if job-ctrl-p
                                 (glish.jobs:wait-for-foreground-job
                                  pid (list pid) (format nil "~{~A~^ ~}" argv)
                                  :err-stream (current-error-stream))
                                 (wait-status-to-exit-code (glish.posix:wait-pid pid)))))
                   (values code (if capture-stdout-p captured nil))))
             (glish.posix:posix-error (e)
               (let ((code (if (= (glish.posix:posix-error-errno e) 2) 127 126)))
                 (format (current-error-stream) "glish: ~A: ~A~%"
                         (first argv) (glish.posix:posix-error-message e))
                 (values code (if capture-stdout-p "" nil)))))
        (dolist (fd cleanup-fds) (ignore-errors (glish.posix:fd-close fd)))
        (dolist (w writers) (ignore-errors (glish.posix:fd-close (car w))))
        (when cap-rfd (ignore-errors (glish.posix:fd-close cap-rfd)))
        (when cap-wfd (ignore-errors (glish.posix:fd-close cap-wfd)))
        (when err-rfd (ignore-errors (glish.posix:fd-close err-rfd)))
        (when err-wfd (ignore-errors (glish.posix:fd-close err-wfd)))))))

;;; Simple commands & functions

(defun call-shell-function (fn-node args state)
  (let ((saved-params (shell-positional-params state)))
    (push-local-scope state)
    (setf (shell-positional-params state) args)
    (unwind-protect
         (handler-case
             (eval-ast (func-body fn-node))
           (shell-return-signal (sig)
             (setf (shell-last-status state) (shell-return-signal-code sig))
             (shell-return-signal-code sig)))
      (setf (shell-positional-params state) saved-params)
      (pop-local-scope state))))

(defun eval-simple-command (node state &key stdin-string capture-stdout-p)
  (let ((assignments (loop for a in (cmd-assignments node)
                           collect (cons (assignment-name a)
                                         (expand-word-to-string (assignment-value a) state))))
        (argv (expand-words (cmd-words node) state))
        (redirects (cmd-redirects node)))
    ;; Assignment-only command (e.g., FOO=1 BAR=2)
    (when (null argv)
      (dolist (pair assignments)
        (set-shell-var state (car pair) (cdr pair)))
      (setf (shell-last-status state) 0)
      (return-from eval-simple-command (values 0 (if capture-stdout-p "" nil))))
    (let* ((cmd-name (first argv))
           (args (rest argv))
           (builtin (glish.builtins:find-builtin cmd-name))
           (fn-node (unless builtin (shell-function state cmd-name))))
      (cond
        (builtin
         (let ((cap-stream (when capture-stdout-p (make-string-output-stream))))
           (let ((*pipe-output-stream* (or cap-stream *pipe-output-stream*))
                 (*pipe-input* (if stdin-string
                                   (make-string-input-stream stdin-string)
                                   *pipe-input*)))
             (with-lisp-redirections (redirects state)
               ;; Temporary assignments for builtins
               (if assignments
                   (progn
                     (push-local-scope state)
                     (dolist (pair assignments)
                       (local-shell-var state (car pair) (cdr pair)))
                     (unwind-protect
                          (let ((code (funcall builtin args state)))
                            (setf (shell-last-status state) code)
                            (values code (when cap-stream (get-output-stream-string cap-stream))))
                       (pop-local-scope state)))
                   (let ((code (funcall builtin args state)))
                     (setf (shell-last-status state) code)
                     (values code (when cap-stream (get-output-stream-string cap-stream)))))))))
        (fn-node
         (let ((cap-stream (when capture-stdout-p (make-string-output-stream))))
           (let ((*pipe-output-stream* (or cap-stream *pipe-output-stream*))
                 (*pipe-input* (if stdin-string
                                   (make-string-input-stream stdin-string)
                                   *pipe-input*)))
             (with-lisp-redirections (redirects state)
               (let ((code (call-shell-function fn-node args state)))
                 (setf (shell-last-status state) code)
                 (values code (when cap-stream (get-output-stream-string cap-stream))))))))
        (t
         (multiple-value-bind (code out)
             (run-external-command argv assignments redirects state
                                   :stdin-string stdin-string
                                   :capture-stdout-p capture-stdout-p)
           (setf (shell-last-status state) code)
           (values code out)))))))

;;; Hybrid Byte / CLOS Pipelines

(defun pure-external-stage-p (node state)
  "Return T when NODE is a simple command targeting an external binary (not builtin/function)."
  (when (simple-command-node-p node)
    (let ((words (cmd-words node)))
      (when words
        (let* ((first-w (first words))
               (parts (word-parts first-w)))
          (when (and (= (length parts) 1) (literal-part-p (first parts)))
            (let ((name (part-text (first parts))))
              (and (not (has-glob-chars-p name))
                   (null (glish.builtins:find-builtin name))
                   (null (shell-function state name))))))))))

(defun eval-external-pipeline (stages state &key background-p)
  "Run a multi-stage external pipeline connected directly via OS pipe(2) FDs."
  (let* ((n (length stages))
         (pipes (loop repeat (1- n)
                      collect (multiple-value-list (glish.posix:make-pipe :cloexec-p t))))
         (pids nil)
         (cmd-parts nil)
         (pgid 0)
         (all-writers nil)
         (cap-rfd nil)
         (cap-wfd nil)
         (need-capture (and (not background-p) (not (null *pipe-output-stream*))))
         (job-ctrl-p (or background-p (and glish.jobs:*interactive-p* (not need-capture)))))
    (when need-capture
      (multiple-value-bind (rfd wfd) (glish.posix:make-pipe :cloexec-p t)
        (setf cap-rfd rfd cap-wfd wfd)))
    (unwind-protect
         (progn
           (loop for stage in stages
                 for i from 0
                 do (let* ((assignments (loop for a in (cmd-assignments stage)
                                              collect (cons (assignment-name a)
                                                            (expand-word-to-string (assignment-value a) state))))
                           (argv (expand-words (cmd-words stage) state)))
                      (push (format nil "~{~A~^ ~}" argv) cmd-parts)
                      (multiple-value-bind (redir-actions cleanup-fds writers)
                          (build-external-redirections (cmd-redirects stage) state)
                        (let ((fd-actions nil))
                          (when (> i 0)
                            (push (list :dup2 (first (nth (1- i) pipes)) 0) fd-actions))
                          (when (< i (1- n))
                            (push (list :dup2 (second (nth i pipes)) 1) fd-actions))
                          (when (and (= i (1- n)) cap-wfd)
                            (push (list :dup2 cap-wfd 1) fd-actions))
                          (setf fd-actions (append (nreverse fd-actions) redir-actions))
                          (handler-case
                              (let ((pid (glish.posix:spawn-process
                                          argv
                                          :env (exported-env-list state assignments)
                                          :cwd (shell-cwd state)
                                          :pgid pgid
                                          :set-pgid-p job-ctrl-p
                                          :fd-actions fd-actions
                                          :search-path-p t
                                          :reset-signals-p t)))
                                (when (and job-ctrl-p (zerop pgid))
                                  (setf pgid pid))
                                (push pid pids))
                            (glish.posix:posix-error (e)
                              (format (current-error-stream) "glish: ~A: ~A~%"
                                      (first argv) (glish.posix:posix-error-message e))
                              (push (if (= (glish.posix:posix-error-errno e) 2) -127 -126) pids)))
                          (dolist (fd cleanup-fds) (ignore-errors (glish.posix:fd-close fd)))
                          (setf all-writers (nconc all-writers writers))))))
           ;; Close all pipe FDs in parent
           (dolist (p pipes)
             (ignore-errors (glish.posix:fd-close (first p)))
             (ignore-errors (glish.posix:fd-close (second p))))
           (setf pipes nil)
           (when cap-wfd (ignore-errors (glish.posix:fd-close cap-wfd)) (setf cap-wfd nil))
           (let ((threads (start-pipe-writers all-writers)))
             (setf all-writers nil)
             (let ((ordered-pids (nreverse pids))
                   (cmd-str (format nil "~{~A~^ | ~}" (nreverse cmd-parts))))
               (when background-p
                 (let* ((live-pids (remove-if-not #'plusp ordered-pids))
                        (j (glish.jobs:register-job pgid live-pids cmd-str :status :running)))
                   (when live-pids
                     (setf (shell-last-bg-pid state) (car (last live-pids))))
                   (when glish.jobs:*interactive-p*
                     (format (current-error-stream) "[~D] ~D~%"
                             (glish.jobs:job-id j) (or (car (last live-pids)) pgid))
                     (finish-output (current-error-stream)))
                   (return-from eval-external-pipeline 0)))
               (when cap-rfd
                 (unwind-protect
                      (let ((s (glish.posix:fd-read-all-string cap-rfd)))
                        (when (> (length s) 0)
                          (write-string s *pipe-output-stream*)))
                   (ignore-errors (glish.posix:fd-close cap-rfd))
                   (setf cap-rfd nil)))
               (dolist (th threads) (sb-thread:join-thread th))
               (if (and job-ctrl-p (> pgid 0) (every #'plusp ordered-pids))
                   (glish.jobs:wait-for-foreground-job
                    pgid ordered-pids cmd-str
                    :pipefail-p (getf (shell-options state) :pipefail)
                    :err-stream (current-error-stream))
                   (let ((statuses (loop for pid in ordered-pids
                                         collect (if (< pid 0)
                                                     (- pid)
                                                     (wait-status-to-exit-code (glish.posix:wait-pid pid))))))
                     (if (getf (shell-options state) :pipefail)
                         (or (find-if-not #'zerop statuses :from-end t) 0)
                         (car (last statuses))))))))
      (dolist (p pipes)
        (ignore-errors (glish.posix:fd-close (first p)))
        (ignore-errors (glish.posix:fd-close (second p))))
      (dolist (w all-writers) (ignore-errors (glish.posix:fd-close (car w))))
      (when cap-rfd (ignore-errors (glish.posix:fd-close cap-rfd)))
      (when cap-wfd (ignore-errors (glish.posix:fd-close cap-wfd))))))

(defun stage-value->string (kind payload)
  (case kind
    (:none nil)
    (:text payload)
    (:lisp-value
     (with-output-to-string (s)
       (write-for-pipe payload s)))
    (otherwise nil)))

(defun eval-hybrid-pipeline (stages state)
  "Run a pipeline containing Lisp stages, builtins, functions, or compound commands.
Lisp -> Lisp stages pass live CLOS/CL objects in *PIPE-INPUT* with zero text serialization."
  (let ((n (length stages))
        (cur-kind :none)
        (cur-payload nil)
        (statuses nil))
    (loop for stage in stages
          for i from 0
          for last-p = (= i (1- n))
          for next-stage = (unless last-p (nth (1+ i) stages))
          for next-is-lisp-p = (and next-stage (lisp-statement-node-p next-stage))
          do (cond
               ((lisp-statement-node-p stage)
                (let* ((in-val (case cur-kind
                                 (:lisp-value cur-payload)
                                 (:text (make-string-input-stream cur-payload))
                                 (otherwise nil)))
                       (cap-stream (unless (and last-p (not next-is-lisp-p))
                                     (make-string-output-stream)))
                       (status 0)
                       (result nil))
                  (let ((*pipe-input* in-val)
                        (*pipe-output-stream* (or cap-stream *pipe-output-stream*)))
                    (with-lisp-redirections ((lisp-redirects stage) state)
                      (handler-case
                          (setf result (eval-lisp-source (lisp-source stage)))
                        (error (e)
                          (format (current-error-stream) "glish: lisp error: ~A~%" e)
                          (setf status 1 result nil)))))
                  (push status statuses)
                  (cond
                    (next-is-lisp-p
                     ;; Pass live Lisp object directly to downstream Lisp stage!
                     (let ((printed (if cap-stream (get-output-stream-string cap-stream) "")))
                       (if (and (null result) (> (length printed) 0))
                           (setf cur-kind :text cur-payload printed)
                           (setf cur-kind :lisp-value cur-payload result))))
                    (last-p
                     (when (zerop status)
                       (with-lisp-redirections ((lisp-redirects stage) state)
                         (write-for-pipe result (current-output-stream)))))
                    (t
                     ;; Downstream is external/builtin: serialize to text
                     (let ((out-str (with-output-to-string (s)
                                      (when cap-stream
                                        (write-string (get-output-stream-string cap-stream) s))
                                      (when (zerop status)
                                        (write-for-pipe result s)))))
                       (setf cur-kind :text cur-payload out-str))))))
               ((simple-command-node-p stage)
                (let ((in-str (stage-value->string cur-kind cur-payload)))
                  (multiple-value-bind (code out)
                      (eval-simple-command stage state
                                           :stdin-string in-str
                                           :capture-stdout-p (not last-p))
                    (push code statuses)
                    (unless last-p
                      (setf cur-kind :text cur-payload (or out ""))))))
               (t
                ;; Compound command as pipeline stage
                (let* ((in-str (stage-value->string cur-kind cur-payload))
                       (cap (unless last-p (make-string-output-stream)))
                       (*pipe-input* (if in-str (make-string-input-stream in-str) *pipe-input*))
                       (*pipe-output-stream* (or cap *pipe-output-stream*))
                       (code (eval-ast stage)))
                  (push code statuses)
                  (unless last-p
                    (setf cur-kind :text cur-payload (get-output-stream-string cap)))))))
    (let ((ordered (nreverse statuses)))
      (if (getf (shell-options state) :pipefail)
          (or (find-if-not #'zerop ordered :from-end t) 0)
          (car (last ordered))))))

(defun eval-pipeline (node state)
  (let* ((stages (pipeline-commands node))
         (status
           (cond
             ((null stages) 0)
             ((= (length stages) 1)
              (eval-ast (first stages)))
             ((and (null *pipe-input*)
                   (every (lambda (s) (pure-external-stage-p s state)) stages))
              (eval-external-pipeline stages state))
             (t
              (eval-hybrid-pipeline stages state)))))
    (when (pipeline-negated-p node)
      (setf status (if (zerop status) 1 0)))
    (setf (shell-last-status state) status)
    status))

;;; Top-level AST Evaluator

(defun eval-ast (node &optional (state *shell*))
  "Evaluate AST NODE in SHELL-STATE and return its integer exit status."
  (let ((*shell* state))
    (cond
      ((null node) 0)
      ((simple-command-node-p node)
       (values (eval-simple-command node state)))
      ((lisp-statement-node-p node)
       (let ((status 0)
             (result nil))
         (with-lisp-redirections ((lisp-redirects node) state)
           (handler-case
               (progn
                 (setf result (eval-lisp-source (lisp-source node)))
                 (write-for-pipe result (current-output-stream)))
             (error (e)
               (format (current-error-stream) "glish: lisp error: ~A~%" e)
               (setf status 1))))
         (setf (shell-last-status state) status)
         status))
      ((pipeline-node-p node)
       (eval-pipeline node state))
      ((and-or-node-p node)
       (let ((lhs (eval-ast (and-or-left node) state)))
         (case (and-or-op node)
           (:and (if (zerop lhs) (eval-ast (and-or-right node) state) lhs))
           (:or  (if (zerop lhs) lhs (eval-ast (and-or-right node) state)))
           (otherwise lhs))))
      ((list-node-p node)
       (let ((status 0))
         (dolist (item (list-items node) status)
           (destructuring-bind (stmt . mode) item
             (if (eq mode :async)
                 (cond
                   ((and (simple-command-node-p stmt) (pure-external-stage-p stmt state))
                    (let ((assignments (loop for a in (cmd-assignments stmt)
                                             collect (cons (assignment-name a)
                                                           (expand-word-to-string (assignment-value a) state))))
                          (argv (expand-words (cmd-words stmt) state)))
                      (setf status (run-external-command argv assignments (cmd-redirects stmt)
                                                         state :background-p t))))
                   ((and (pipeline-node-p stmt)
                         (every (lambda (s) (pure-external-stage-p s state))
                                (pipeline-commands stmt)))
                    (setf status (eval-external-pipeline (pipeline-commands stmt) state
                                                         :background-p t)))
                   (t
                    (let ((sub (clone-shell-state state)))
                      (sb-thread:make-thread
                       (lambda () (eval-ast stmt sub))
                       :name "glish-async")
                      (setf status 0))))
                 (setf status (eval-ast stmt state)))
             (setf (shell-last-status state) status)
             (when (shell-exit-requested-p state)
               (return (shell-exit-code state)))))))
      ((subshell-node-p node)
       (let* ((sub-state (clone-shell-state state))
              (saved-cwd (glish.posix:shell-getcwd))
              (status 0))
         (with-lisp-redirections ((subshell-redirects node) state)
           (unwind-protect
                (handler-case
                    (setf status (eval-ast (subshell-body node) sub-state))
                  (shell-exit-signal (sig)
                    (setf status (shell-exit-signal-code sig))))
             (ignore-errors (glish.posix:shell-chdir saved-cwd))))
         (setf (shell-last-status state) status)
         status))
      ((brace-group-node-p node)
       (with-lisp-redirections ((brace-redirects node) state)
         (eval-ast (brace-body node) state)))
      ((if-node-p node)
       (with-lisp-redirections ((if-redirects node) state)
         (loop for (cond-ast . then-ast) in (if-clauses node)
               when (zerop (eval-ast cond-ast state))
                 return (eval-ast then-ast state)
               finally (return (if (if-else node)
                                   (eval-ast (if-else node) state)
                                   (progn (setf (shell-last-status state) 0) 0))))))
      ((for-node-p node)
       (with-lisp-redirections ((for-redirects node) state)
         (let* ((var (for-var node))
                (raw-words (for-words node))
                (items (if (eq raw-words :positional)
                           (shell-positional-params state)
                           (expand-words raw-words state)))
                (status 0))
           (block for-loop
             (dolist (item items)
               (set-shell-var state var item)
               (handler-case
                   (setf status (eval-ast (for-body node) state))
                 (shell-break-signal (sig)
                   (if (> (shell-break-signal-levels sig) 1)
                       (signal 'shell-break-signal :levels (1- (shell-break-signal-levels sig)))
                       (return-from for-loop)))
                 (shell-continue-signal (sig)
                   (when (> (shell-continue-signal-levels sig) 1)
                     (signal 'shell-continue-signal :levels (1- (shell-continue-signal-levels sig))))))))
           (setf (shell-last-status state) status)
           status)))
      ((while-node-p node)
       (with-lisp-redirections ((while-redirects node) state)
         (let ((until-p (while-until-p node))
               (status 0))
           (block while-loop
             (loop
               (let ((cond-status (eval-ast (while-cond node) state)))
                 (unless (if until-p (not (zerop cond-status)) (zerop cond-status))
                   (return-from while-loop)))
               (handler-case
                   (setf status (eval-ast (while-body node) state))
                 (shell-break-signal (sig)
                   (if (> (shell-break-signal-levels sig) 1)
                       (signal 'shell-break-signal :levels (1- (shell-break-signal-levels sig)))
                       (return-from while-loop)))
                 (shell-continue-signal (sig)
                   (when (> (shell-continue-signal-levels sig) 1)
                     (signal 'shell-continue-signal :levels (1- (shell-continue-signal-levels sig))))))))
           (setf (shell-last-status state) status)
           status)))
      ((case-node-p node)
       (with-lisp-redirections ((case-redirects node) state)
         (let ((subject (expand-word-to-string (case-word node) state)))
           (loop for (patterns . body) in (case-items node)
                 when (some (lambda (pw)
                              (glob-match-p (expand-word-to-string pw state) subject))
                            patterns)
                   return (eval-ast body state)
                 finally (return (progn (setf (shell-last-status state) 0) 0))))))
      ((function-def-node-p node)
       (set-shell-function state (func-name node) node)
       (setf (shell-last-status state) 0)
       0)
      (t
       (error "Unsupported AST node: ~S" node)))))

(defun eval-string (input &optional (state (or *shell* (make-shell-state))))
  "Parse and evaluate INPUT string in STATE, returning its integer exit status."
  (let ((*shell* state))
    (let ((ast (glish.parser:parse-input input)))
      (if ast
          (eval-ast ast state)
          (shell-last-status state)))))
