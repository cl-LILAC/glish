;;;; eval.lisp — Word expansion, globbing, redirections, hybrid byte/CLOS pipelines, and evaluator

(in-package #:glish.eval)

(declaim (ftype (function (string) (or null function)) glish.builtins:find-builtin))

;;; Dynamic I/O & hybrid pipeline specials

(defvar *pipe-input* nil
  "Input for the current Lisp pipeline stage: a Lisp object from an upstream Lisp stage,
a readable character stream from an upstream external stage, or NIL.")

(defvar *pipe-input-fd* nil
  "When non-NIL, OS read file descriptor backing *PIPE-INPUT* for external child commands.")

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
  (if (and glish.data:*pretty-tables-p*
           (eq stream *standard-output*)
           (glish.posix:isa-tty-p 1)
           (glish.data:tabular-object-p object))
      (glish.data:format-table object :stream stream :ansi-p t)
      (dolist (item object)
        (write-for-pipe item stream))))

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

;;; O(N) string deduplication

(defun dedup-strings (strings)
  "Remove duplicate strings in O(N) time using an EQUAL hash table, preserving first-seen order."
  (let ((seen (make-hash-table :test #'equal :size (max 16 (length strings))))
        (out nil))
    (dolist (s strings (nreverse out))
      (unless (gethash s seen)
        (setf (gethash s seen) t)
        (push s out)))))

;;; Glob pattern matching & filesystem expansion

(defun %match-glob-class (pattern pidx p-end ch)
  "Match bracket expression starting at PIDX (just after '[').
Returns (values matched-p next-p) or (values NIL NIL) if unclosed."
  (declare (type string pattern)
           (type fixnum pidx p-end)
           (type character ch))
  (let ((neg nil)
        (matched nil)
        (i pidx))
    (declare (type fixnum i))
    (when (and (< i p-end)
               (let ((c (char pattern i)))
                 (or (char= c #\!) (char= c #\^))))
      (setf neg t)
      (incf i))
    (let ((first-pos i))
      (declare (type fixnum first-pos))
      (loop while (< i p-end)
            do (let ((c (char pattern i)))
                 (when (and (char= c #\]) (> i first-pos))
                   (return-from %match-glob-class
                     (values (if neg (not matched) matched) (1+ i))))
                 (if (and (< (+ i 2) p-end)
                          (char= (char pattern (1+ i)) #\-)
                          (char/= (char pattern (+ i 2)) #\]))
                     (let ((hi (char pattern (+ i 2))))
                       (when (and (char<= c ch) (char<= ch hi))
                         (setf matched t))
                       (incf i 3))
                     (progn
                       (when (char= c ch)
                         (setf matched t))
                       (incf i))))))
    ;; Unclosed '[' — treat literally
    (values nil nil)))

(defun %glob-match-range-p (pattern p-start p-end text t-start t-end)
  "Iterative two-pointer O(P*T) glob matcher on PATTERN[P-START..P-END) vs TEXT[T-START..T-END)."
  (declare (type string pattern text)
           (type fixnum p-start p-end t-start t-end))
  (let ((p p-start)
        (ti t-start)
        (star-p -1)
        (star-t 0))
    (declare (type fixnum p ti star-p star-t))
    (loop while (< ti t-end)
          do (cond
               ((and (< p p-end) (char= (char pattern p) #\*))
                ;; Collapse consecutive '*'
                (loop while (and (< p p-end) (char= (char pattern p) #\*))
                      do (incf p))
                (when (= p p-end)
                  (return-from %glob-match-range-p t))
                (setf star-p p
                      star-t ti))
               ((and (< p p-end) (char= (char pattern p) #\?))
                (incf p)
                (incf ti))
               ((and (< p p-end) (char= (char pattern p) #\\))
                (let ((next-p (if (< (1+ p) p-end) (+ p 2) (1+ p)))
                      (want (if (< (1+ p) p-end) (char pattern (1+ p)) #\\)))
                  (if (char= want (char text ti))
                      (setf p next-p ti (1+ ti))
                      (if (>= star-p 0)
                          (progn (incf star-t) (setf ti star-t p star-p))
                          (return-from %glob-match-range-p nil)))))
               ((and (< p p-end) (char= (char pattern p) #\[))
                (multiple-value-bind (ok next-p)
                    (%match-glob-class pattern (1+ p) p-end (char text ti))
                  (cond
                    ((and next-p ok)
                     (setf p next-p ti (1+ ti)))
                    ((and (null next-p) (char= #\[ (char text ti)))
                     (incf p)
                     (incf ti))
                    ((>= star-p 0)
                     (incf star-t)
                     (setf ti star-t p star-p))
                    (t
                     (return-from %glob-match-range-p nil)))))
               ((and (< p p-end) (char= (char pattern p) (char text ti)))
                (incf p)
                (incf ti))
               ((>= star-p 0)
                (incf star-t)
                (setf ti star-t p star-p))
               (t
                (return-from %glob-match-range-p nil))))
    ;; Consume trailing '*'
    (loop while (and (< p p-end) (char= (char pattern p) #\*))
          do (incf p))
    (= p p-end)))

(defun glob-match-p (pattern text &optional (p-idx 0) (t-idx 0))
  "Match shell glob PATTERN (*, ?, [...], \\) against TEXT in O(P*T) worst-case time."
  (%glob-match-range-p pattern p-idx (length pattern) text t-idx (length text)))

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
    (sort (dedup-strings results) #'string<)))

;;; Parameter expansion helpers

(defun strip-prefix-glob (value pat greedy-p)
  (let ((len (length value))
        (plen (length pat)))
    (if greedy-p
        (loop for i from len downto 0
              when (%glob-match-range-p pat 0 plen value 0 i)
                return (subseq value i)
              finally (return value))
        (loop for i from 0 to len
              when (%glob-match-range-p pat 0 plen value 0 i)
                return (subseq value i)
              finally (return value)))))

(defun strip-suffix-glob (value pat greedy-p)
  (let ((len (length value))
        (plen (length pat)))
    (if greedy-p
        (loop for i from 0 to len
              when (%glob-match-range-p pat 0 plen value i len)
                return (subseq value 0 i)
              finally (return value))
        (loop for i from len downto 0
              when (%glob-match-range-p pat 0 plen value i len)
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

;;; Integer Arithmetic Evaluator for $(( ... ))

(defun eval-arithmetic (source state)
  "Evaluate a Bash-compatible integer arithmetic expression string in STATE."
  ;; First expand any $var / ${var} references inside the expression
  (let* ((expanded
           (with-output-to-string (out)
             (let ((i 0) (len (length source)))
               (loop while (< i len)
                     do (let ((c (char source i)))
                          (if (and (char= c #\$) (< (1+ i) len))
                              (let ((n (char source (1+ i))))
                                (cond
                                  ((char= n #\{)
                                   (let ((close (position #\} source :start (+ i 2))))
                                     (if close
                                         (let ((name (subseq source (+ i 2) close)))
                                           (write-string (or (shell-var state name) "0") out)
                                           (setf i (1+ close)))
                                         (progn (write-char c out) (incf i)))))
                                  ((or (alpha-char-p n) (char= n #\_))
                                   (let ((j (1+ i)))
                                     (loop while (and (< j len)
                                                      (or (alphanumericp (char source j))
                                                          (char= (char source j) #\_)))
                                           do (incf j))
                                     (let ((name (subseq source (1+ i) j)))
                                       (write-string (or (shell-var state name) "0") out)
                                       (setf i j))))
                                  (t (write-char c out) (incf i))))
                              (progn (write-char c out) (incf i))))))))
         (len (length expanded))
         (pos 0))
    (labels ((skip-ws ()
               (loop while (and (< pos len) (member (char expanded pos) '(#\Space #\Tab #\Newline #\Return)))
                     do (incf pos)))
             (peek () (skip-ws) (when (< pos len) (char expanded pos)))
             (match-str (s)
               (skip-ws)
               (let ((slen (length s)))
                 (when (and (<= (+ pos slen) len)
                            (string= expanded s :start1 pos :end1 (+ pos slen)))
                   (incf pos slen)
                   t)))
             (read-ident ()
               (skip-ws)
               (when (and (< pos len) (or (alpha-char-p (char expanded pos)) (char= (char expanded pos) #\_)))
                 (let ((st pos))
                   (loop while (and (< pos len)
                                    (or (alphanumericp (char expanded pos))
                                        (char= (char expanded pos) #\_)))
                         do (incf pos))
                   (subseq expanded st pos))))
             (var-int (name)
               (let ((v (shell-var state name)))
                 (if (and v (> (length v) 0))
                     (or (ignore-errors (parse-integer (string-trim '(#\Space #\Tab) v))) 0)
                     0)))
             (parse-comma ()
               (let ((v (parse-assign)))
                 (loop while (match-str ",") do (setf v (parse-assign)))
                 v))
             (parse-assign ()
               (skip-ws)
               (let ((saved pos)
                     (id (read-ident)))
                 (when id
                   (skip-ws)
                   (let ((op (cond
                               ((and (<= (+ pos 2) len)
                                     (member (subseq expanded pos (+ pos 2))
                                             '("+=" "-=" "*=" "/=" "%=") :test #'string=))
                                (prog1 (subseq expanded pos (+ pos 2)) (incf pos 2)))
                               ((and (< pos len)
                                     (char= (char expanded pos) #\=)
                                     (not (and (< (1+ pos) len) (char= (char expanded (1+ pos)) #\=))))
                                (incf pos) "=")
                               (t nil))))
                     (when op
                       (let* ((rhs (parse-assign))
                              (cur (var-int id))
                              (val (cond
                                     ((string= op "=")  rhs)
                                     ((string= op "+=") (+ cur rhs))
                                     ((string= op "-=") (- cur rhs))
                                     ((string= op "*=") (* cur rhs))
                                     ((string= op "/=") (if (zerop rhs) (error "Division by zero") (truncate cur rhs)))
                                     ((string= op "%=") (if (zerop rhs) (error "Division by zero") (rem cur rhs))))))
                         (set-shell-var state id (princ-to-string val))
                         (return-from parse-assign val)))))
                 (setf pos saved)
                 (parse-ternary)))
             (parse-ternary ()
               (let ((c (parse-log-or)))
                 (if (match-str "?")
                     (let ((then-v (parse-comma)))
                       (unless (match-str ":") (error "Expected ':' in ternary expression"))
                       (let ((else-v (parse-ternary)))
                         (if (zerop c) else-v then-v)))
                     c)))
             (parse-log-or ()
               (let ((v (parse-log-and)))
                 (loop while (match-str "||")
                       do (let ((r (parse-log-and)))
                            (setf v (if (or (not (zerop v)) (not (zerop r))) 1 0))))
                 v))
             (parse-log-and ()
               (let ((v (parse-bit-or)))
                 (loop while (match-str "&&")
                       do (let ((r (parse-bit-or)))
                            (setf v (if (and (not (zerop v)) (not (zerop r))) 1 0))))
                 v))
             (parse-bit-or ()
               (let ((v (parse-bit-xor)))
                 (loop while (and (eql (peek) #\|) (not (and (< (1+ pos) len) (char= (char expanded (1+ pos)) #\|))))
                       do (incf pos) (setf v (logior v (parse-bit-xor))))
                 v))
             (parse-bit-xor ()
               (let ((v (parse-bit-and)))
                 (loop while (match-str "^")
                       do (setf v (logxor v (parse-bit-and))))
                 v))
             (parse-bit-and ()
               (let ((v (parse-eq)))
                 (loop while (and (eql (peek) #\&) (not (and (< (1+ pos) len) (char= (char expanded (1+ pos)) #\&))))
                       do (incf pos) (setf v (logand v (parse-eq))))
                 v))
             (parse-eq ()
               (let ((v (parse-rel)))
                 (loop
                   (cond
                     ((match-str "==") (setf v (if (= v (parse-rel)) 1 0)))
                     ((match-str "!=") (setf v (if (/= v (parse-rel)) 1 0)))
                     (t (return v))))))
             (parse-rel ()
               (let ((v (parse-shift)))
                 (loop
                   (cond
                     ((match-str "<=") (setf v (if (<= v (parse-shift)) 1 0)))
                     ((match-str ">=") (setf v (if (>= v (parse-shift)) 1 0)))
                     ((and (eql (peek) #\<) (not (and (< (1+ pos) len) (char= (char expanded (1+ pos)) #\<))))
                      (incf pos) (setf v (if (< v (parse-shift)) 1 0)))
                     ((and (eql (peek) #\>) (not (and (< (1+ pos) len) (char= (char expanded (1+ pos)) #\>))))
                      (incf pos) (setf v (if (> v (parse-shift)) 1 0)))
                     (t (return v))))))
             (parse-shift ()
               (let ((v (parse-add)))
                 (loop
                   (cond
                     ((match-str "<<") (setf v (ash v (parse-add))))
                     ((match-str ">>") (setf v (ash v (- (parse-add)))))
                     (t (return v))))))
             (parse-add ()
               (let ((v (parse-mul)))
                 (loop
                   (cond
                     ((match-str "+") (setf v (+ v (parse-mul))))
                     ((match-str "-") (setf v (- v (parse-mul))))
                     (t (return v))))))
             (parse-mul ()
               (let ((v (parse-pow)))
                 (loop
                   (cond
                     ((and (eql (peek) #\*) (not (and (< (1+ pos) len) (char= (char expanded (1+ pos)) #\*))))
                      (incf pos) (setf v (* v (parse-pow))))
                     ((match-str "/")
                      (let ((d (parse-pow)))
                        (when (zerop d) (error "Division by zero"))
                        (setf v (truncate v d))))
                     ((match-str "%")
                      (let ((d (parse-pow)))
                        (when (zerop d) (error "Division by zero"))
                        (setf v (rem v d))))
                     (t (return v))))))
             (parse-pow ()
               (let ((base (parse-unary)))
                 (if (match-str "**")
                     (expt base (max 0 (parse-pow)))
                     base)))
             (parse-unary ()
               (cond
                 ((match-str "+") (parse-unary))
                 ((match-str "-") (- (parse-unary)))
                 ((match-str "!") (if (zerop (parse-unary)) 1 0))
                 ((match-str "~") (lognot (parse-unary)))
                 (t (parse-primary))))
             (parse-primary ()
               (skip-ws)
               (let ((c (peek)))
                 (cond
                   ((null c) 0)
                   ((char= c #\()
                    (incf pos)
                    (let ((v (parse-comma)))
                      (match-str ")")
                      v))
                   ((digit-char-p c)
                    (cond
                      ((and (char= c #\0) (< (1+ pos) len) (member (char expanded (1+ pos)) '(#\x #\X)))
                       (incf pos 2)
                       (let ((st pos))
                         (loop while (and (< pos len) (digit-char-p (char expanded pos) 16)) do (incf pos))
                         (parse-integer expanded :start st :end pos :radix 16)))
                      (t
                       (let ((st pos))
                         (loop while (and (< pos len) (digit-char-p (char expanded pos))) do (incf pos))
                         (parse-integer expanded :start st :end pos)))))
                   ((or (alpha-char-p c) (char= c #\_))
                    (var-int (read-ident)))
                   (t (error "Unexpected character '~C' in arithmetic expression" c))))))
      (skip-ws)
      (if (>= pos len) 0 (parse-comma)))))

;;; Brace Expansion: {a,b,c}, {1..5}, {1..10..2}, {a..e}

(defun parse-brace-sequence (body)
  "If BODY matches START..END[..STEP] (integers or single ASCII letters), return expanded string list."
  (let ((dot1 (search ".." body)))
    (when (and dot1 (> dot1 0))
      (let* ((a (subseq body 0 dot1))
             (rest (subseq body (+ dot1 2)))
             (dot2 (search ".." rest))
             (b (if dot2 (subseq rest 0 dot2) rest))
             (step-str (when dot2 (subseq rest (+ dot2 2)))))
        (cond
          ;; Integer range
          ((and (ignore-errors (parse-integer a))
                (ignore-errors (parse-integer b))
                (or (null step-str) (ignore-errors (parse-integer step-str))))
           (let* ((na (parse-integer a))
                  (nb (parse-integer b))
                  (raw-step (if step-str (abs (parse-integer step-str)) 1))
                  (step (if (zerop raw-step) 1 raw-step)))
             (if (<= na nb)
                 (loop for k from na to nb by step collect (princ-to-string k))
                 (loop for k from na downto nb by step collect (princ-to-string k)))))
          ;; Single-letter range {a..e}
          ((and (= (length a) 1) (= (length b) 1)
                (alpha-char-p (char a 0)) (alpha-char-p (char b 0))
                (or (null step-str) (ignore-errors (parse-integer step-str))))
           (let* ((ca (char-code (char a 0)))
                  (cb (char-code (char b 0)))
                  (raw-step (if step-str (abs (parse-integer step-str)) 1))
                  (step (if (zerop raw-step) 1 raw-step)))
             (if (<= ca cb)
                 (loop for k from ca to cb by step collect (string (code-char k)))
                 (loop for k from ca downto cb by step collect (string (code-char k))))))
          (t nil))))))

(defun split-top-level-commas (body)
  "Split BODY on commas at brace-depth 0. Returns NIL if no top-level comma exists."
  (let ((parts nil)
        (start 0)
        (depth 0)
        (found-comma nil)
        (len (length body)))
    (loop for i from 0 below len
          for c = (char body i)
          do (cond
               ((char= c #\{) (incf depth))
               ((char= c #\}) (when (> depth 0) (decf depth)))
               ((and (char= c #\,) (zerop depth))
                (setf found-comma t)
                (push (subseq body start i) parts)
                (setf start (1+ i)))))
    (when found-comma
      (push (subseq body start) parts)
      (nreverse parts))))

(defun expand-braces-string (str)
  "Expand Bash-style brace expressions ({a,b}, {1..5}, nested) in unquoted STR."
  (let ((len (length str))
        (open-idx nil)
        (close-idx nil))
    ;; Find first balanced { ... } that is either a comma list or a .. sequence
    (loop for i from 0 below len
          when (char= (char str i) #\{)
            do (let ((depth 0))
                 (loop for j from i below len
                       do (cond ((char= (char str j) #\{) (incf depth))
                                ((char= (char str j) #\})
                                 (decf depth)
                                 (when (zerop depth)
                                   (let ((body (subseq str (1+ i) j)))
                                     (when (or (split-top-level-commas body)
                                               (parse-brace-sequence body))
                                       (setf open-idx i close-idx j)))
                                   (return))))))
               (when close-idx (return)))
    (if (null close-idx)
        (list str)
        (let* ((prefix (subseq str 0 open-idx))
               (body (subseq str (1+ open-idx) close-idx))
               (suffix (subseq str (1+ close-idx)))
               (alts (or (split-top-level-commas body)
                         (parse-brace-sequence body))))
          (loop for alt in alts
                nconc (expand-braces-string (concatenate 'string prefix alt suffix)))))))

;;; Process substitution <(cmd) and >(cmd)

(defvar *proc-subst-cleanups* nil
  "List of cleanup thunks registered during expansion of <(cmd) / >(cmd) for the active command.")

(defun expand-proc-subst (part state)
  "Spawn process substitution AST connected to an OS pipe and return \"/dev/fd/<n>\"."
  (let ((dir (proc-subst-dir part))
        (ast (proc-subst-ast part)))
    (multiple-value-bind (rfd wfd) (glish.posix:make-pipe :cloexec-p t)
      (let* ((sub-state (clone-shell-state state))
             (keep-fd (if (eq dir :in) rfd wfd))
             (child-fd (if (eq dir :in) wfd rfd))
             (thread
               (progn
                 ;; Only keep-fd is inherited by the spawned command (/dev/fd/N);
                 ;; child-fd stays FD_CLOEXEC so the child cannot hold its own write end open.
                 (sb-posix:fcntl keep-fd sb-posix:f-setfd 0)
                 (sb-thread:make-thread
                  (lambda ()
                    (unwind-protect
                         (if (eq dir :in)
                             (let ((out (make-string-output-stream)))
                               (let ((*shell* sub-state)
                                     (*pipe-output-stream* out))
                                 (ignore-errors (eval-ast ast sub-state)))
                               (let ((s (get-output-stream-string out)))
                                 (when (> (length s) 0)
                                   (ignore-errors (glish.posix:fd-write-all-string child-fd s)))))
                             (let* ((s (ignore-errors (glish.posix:fd-read-all-string child-fd)))
                                    (*shell* sub-state)
                                    (*pipe-input* (make-string-input-stream (or s ""))))
                               (ignore-errors (eval-ast ast sub-state))))
                      (ignore-errors (glish.posix:fd-close child-fd))))
                  :name "glish-proc-subst"))))
        (push (lambda ()
                (ignore-errors (glish.posix:fd-close keep-fd))
                (ignore-errors (sb-thread:join-thread thread)))
              *proc-subst-cleanups*)
        (format nil "/dev/fd/~D" keep-fd)))))

(defmacro with-proc-subst-cleanup (&body body)
  `(let ((*proc-subst-cleanups* nil))
     (unwind-protect
          (progn ,@body)
       (dolist (fn *proc-subst-cleanups*)
         (ignore-errors (funcall fn))))))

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
  (let ((finished nil)
        (cur (make-string-output-stream))
        (saw-at-p nil))
    (labels ((flush-word ()
               (push (get-output-stream-string cur) finished))
           (append-sequence (elems)
             (when elems
               (write-string (first elems) cur)
               (when (rest elems)
                 (flush-word)
                 (loop for cell on (rest elems)
                       do (if (cdr cell)
                              (push (car cell) finished)
                              (write-string (car cell) cur)))))))
      (dolist (p parts)
        (cond
          ((literal-part-p p)
           (write-string (part-text p) cur))
          ((var-ref-part-p p)
           (if (and (string= (var-name p) "@") (null (var-op p)))
               (let ((params (shell-positional-params state)))
                 (setf saw-at-p t)
                 (append-sequence params))
               (write-string (expand-var-ref p state) cur)))
          ((cmd-subst-part-p p)
           (write-string (eval-cmd-subst (cmd-subst-ast p) state) cur))
          ((arith-part-p p)
           (write-string (princ-to-string (eval-arithmetic (arith-source p) state)) cur))
          ((lisp-eval-part-p p)
           (write-string (value->arg-string (eval-lisp-source (lisp-source p))) cur))
          ((lisp-splice-part-p p)
           (let ((val (eval-lisp-source (lisp-source p))))
             (if (and (typep val 'sequence) (not (stringp val)))
                 (append-sequence (map 'list #'value->arg-string val))
                 (write-string (value->arg-string val) cur))))))
      (flush-word)
      (let ((words (nreverse finished)))
        (if (and saw-at-p (null (shell-positional-params state))
                 (= (length words) 1) (string= (first words) ""))
            nil
            words)))))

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
               ((arith-part-p p)
                (write-string (princ-to-string (eval-arithmetic (arith-source p) state)) out))
               ((proc-subst-part-p p)
                (write-string (expand-proc-subst p state) out))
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
    ;; Fast path: standalone <(cmd) / >(cmd) process substitution
    (when (and (= (length parts) 1) (proc-subst-part-p (first parts)))
      (return-from expand-word (list (expand-proc-subst (first parts) state))))
    ;; Fast path: standalone unquoted brace expansion (single literal part containing { and })
    (when (and (= (length parts) 1)
               (literal-part-p (first parts))
               (find #\{ (part-text (first parts)))
               (find #\} (part-text (first parts))))
      (let ((braced (expand-braces-string (part-text (first parts)))))
        (when (> (length braced) 1)
          (return-from expand-word
            (loop for s in braced
                  for tilde-s = (expand-tilde s state)
                  nconc (if (has-glob-chars-p tilde-s)
                            (or (expand-glob tilde-s (shell-cwd state)) (list tilde-s))
                            (list tilde-s)))))))
    ;; General expansion tracking whether unquoted glob characters or quotes appeared
    (let ((finished nil) ; reversed list of (text . globbable-p)
          (cur-stream (make-string-output-stream))
          (cur-glob-p nil)
          (had-quote-or-literal-p nil))
      (labels ((append-text (str glob-p)
                 (write-string str cur-stream)
                 (when glob-p (setf cur-glob-p t)))
             (flush-chunk ()
               (push (cons (get-output-stream-string cur-stream) cur-glob-p) finished)
               (setf cur-glob-p nil))
             (append-sequence (elems)
               (when elems
                 (write-string (first elems) cur-stream)
                 (when (rest elems)
                   (flush-chunk)
                   (loop for cell on (rest elems)
                         do (if (cdr cell)
                                (push (cons (car cell) nil) finished)
                                (write-string (car cell) cur-stream)))))))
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
                    (append-sequence (expand-double-quoted (part-parts p) state)))
                   ((var-ref-part-p p)
                    (let ((val (expand-var-ref p state)))
                      (append-text val (has-glob-chars-p val))))
                   ((cmd-subst-part-p p)
                    (append-text (eval-cmd-subst (cmd-subst-ast p) state) nil))
                   ((arith-part-p p)
                    (setf had-quote-or-literal-p t)
                    (append-text (princ-to-string (eval-arithmetic (arith-source p) state)) nil))
                   ((proc-subst-part-p p)
                    (setf had-quote-or-literal-p t)
                    (append-text (expand-proc-subst p state) nil))
                   ((lisp-eval-part-p p)
                    (setf had-quote-or-literal-p t)
                    (append-text (value->arg-string (eval-lisp-source (lisp-source p))) nil))
                   ((lisp-splice-part-p p)
                    (let ((val (eval-lisp-source (lisp-source p))))
                      (cond
                        ((null val) nil)
                        ((and (typep val 'sequence) (not (stringp val)))
                         (append-sequence (map 'list #'value->arg-string val)))
                        (t (append-text (value->arg-string val) nil)))))))
        (flush-chunk))
      (let ((chunks (nreverse finished))
            (out nil))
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

;;; Streaming OS pipe FD stream helpers

(defun make-pipe-input-stream (fd)
  "Wrap OS read FD in an SBCL UTF-8 character input stream that owns FD."
  (sb-sys:make-fd-stream fd
                         :input t
                         :element-type 'character
                         :external-format '(:utf-8 :replacement #\Replacement_Character)
                         :buffering :full
                         :auto-close t
                         :name "glish-pipe-in"))

(defun make-pipe-output-stream (fd)
  "Wrap OS write FD in an SBCL UTF-8 character output stream that owns FD."
  (sb-sys:make-fd-stream fd
                         :output t
                         :element-type 'character
                         :external-format :utf-8
                         :buffering :full
                         :auto-close t
                         :name "glish-pipe-out"))

(defun close-pipe-output-stream (stream)
  "Flush and close a pipe output stream, tolerating EPIPE/broken-pipe cleanly."
  (when stream
    (let ((ok (ignore-errors
                (finish-output stream)
                (close stream)
                t)))
      (unless ok
        (ignore-errors (close stream :abort t))))))

(defun stream-fd-to-character-stream (fd target-stream)
  "Copy UTF-8 characters from OS FD to TARGET-STREAM in 4 KiB chunks.
Takes ownership of FD and closes it on EOF or broken pipe."
  (let ((in-stream nil)
        (raw-fd fd))
    (unwind-protect
         (progn
           (setf in-stream (make-pipe-input-stream raw-fd)
                 raw-fd nil)
           (let ((buf (make-string 4096)))
             (handler-case
                 (loop for n = (read-sequence buf in-stream)
                       while (> n 0)
                       do (write-string buf target-stream :end n))
               (stream-error (e)
                 (if (eq (stream-error-stream e) target-stream)
                     (return-from stream-fd-to-character-stream nil)
                     (error e)))))
           t)
      (when in-stream (ignore-errors (close in-stream)))
      (when raw-fd (ignore-errors (glish.posix:fd-close raw-fd))))))

(defun pump-input-to-fd (input-val wfd)
  "Stream INPUT-VAL (stream or Lisp object) to OS pipe WFD, closing WFD on completion or EPIPE."
  (let ((out-stream nil)
        (raw-fd wfd))
    (unwind-protect
         (progn
           (setf out-stream (make-pipe-output-stream raw-fd)
                 raw-fd nil)
           (handler-case
               (if (streamp input-val)
                   (let ((buf (make-string 4096)))
                     (loop for n = (read-sequence buf input-val)
                           while (> n 0)
                           do (write-string buf out-stream :end n)))
                   (write-for-pipe input-val out-stream))
             (stream-error () nil)))
      (when out-stream (close-pipe-output-stream out-stream))
      (when raw-fd (ignore-errors (glish.posix:fd-close raw-fd))))))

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
      ;; Feed stdin-string or inherited pipeline read FD (explicit stdin redirections applied later win)
      (cond
        (stdin-string
         (multiple-value-bind (rfd wfd) (glish.posix:make-pipe :cloexec-p t)
           (push rfd cleanup-fds)
           (push (list :dup2 rfd 0) fd-actions)
           (push (cons wfd stdin-string) writers)))
        ((and *pipe-input-fd* (not background-p))
         (push (list :dup2 *pipe-input-fd* 0) fd-actions)))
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
                                (stream-fd-to-character-stream efd estream))
                              :name "glish-err-reader"))))
                   (when cap-rfd
                     (let ((rfd cap-rfd))
                       (setf cap-rfd nil)
                       (if capture-stdout-p
                           (unwind-protect
                                (setf captured (glish.posix:fd-read-all-string rfd))
                             (ignore-errors (glish.posix:fd-close rfd)))
                           (stream-fd-to-character-stream rfd *pipe-output-stream*))))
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

;;; Simple commands, live alias expansion, defcmd, & functions

(defvar *expanding-aliases* nil
  "Cycle-guard list of alias names currently being expanded.")

(defun expand-alias-for-node (node state)
  "If NODE's first word is an unquoted literal matching a shell alias, return a rewritten SIMPLE-COMMAND-NODE."
  (let ((words (cmd-words node)))
    (when (and words (null (cmd-assignments node)))
      (let* ((w0 (first words))
             (parts (word-parts w0)))
        (when (and (= (length parts) 1) (literal-part-p (first parts)))
          (let* ((name (part-text (first parts)))
                 (alias-val (and (not (member name *expanding-aliases* :test #'string=))
                                 (shell-alias state name))))
            (when alias-val
              (let ((alias-ast (ignore-errors (glish.parser:parse-input alias-val))))
                (when (simple-command-node-p alias-ast)
                  (let ((*expanding-aliases* (cons name *expanding-aliases*))
                        (merged (make-simple-command-node
                                 :assignments (append (cmd-assignments alias-ast) (cmd-assignments node))
                                 :words (append (cmd-words alias-ast) (rest words))
                                 :redirects (append (cmd-redirects alias-ast) (cmd-redirects node)))))
                    (return-from expand-alias-for-node
                      (or (expand-alias-for-node merged state) merged)))))))))))
  node)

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

(defun eval-simple-command (node state &key stdin-string capture-stdout-p return-lisp-value-p)
  (with-proc-subst-cleanup
    (let* ((node (expand-alias-for-node node state))
           (assignments (loop for a in (cmd-assignments node)
                              collect (cons (assignment-name a)
                                            (expand-word-to-string (assignment-value a) state))))
           (argv (expand-words (cmd-words node) state))
           (redirects (cmd-redirects node)))
      ;; Assignment-only command (e.g., FOO=1 BAR=2)
      (when (null argv)
        (dolist (pair assignments)
          (set-shell-var state (car pair) (cdr pair)))
        (setf (shell-last-status state) 0)
        (return-from eval-simple-command (values 0 (if capture-stdout-p "" nil) nil)))
      (let* ((cmd-name (first argv))
             (args (rest argv))
             (defcmd-entry (glish.defcmd:find-defcmd cmd-name))
             (builtin (unless defcmd-entry (glish.builtins:find-builtin cmd-name)))
             (fn-node (unless (or defcmd-entry builtin) (shell-function state cmd-name))))
        (cond
          (defcmd-entry
           (let ((cap-stream (when capture-stdout-p (make-string-output-stream))))
             (let ((*pipe-output-stream* (or cap-stream *pipe-output-stream*))
                   (*pipe-input* (if stdin-string
                                     (make-string-input-stream stdin-string)
                                     *pipe-input*)))
               (with-lisp-redirections (redirects state)
                 (multiple-value-bind (code val)
                     (glish.defcmd:call-defcmd defcmd-entry args
                                               :out-stream (current-output-stream)
                                               :err-stream (current-error-stream))
                   (setf (shell-last-status state) code)
                   (cond
                     (return-lisp-value-p
                      (values code (when cap-stream (get-output-stream-string cap-stream)) val))
                     (t
                      (when (and (zerop code) val)
                        (write-for-pipe val (current-output-stream)))
                      (values code (when cap-stream (get-output-stream-string cap-stream)) nil))))))))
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
                              (values code (when cap-stream (get-output-stream-string cap-stream)) nil))
                         (pop-local-scope state)))
                     (let ((code (funcall builtin args state)))
                       (setf (shell-last-status state) code)
                       (values code (when cap-stream (get-output-stream-string cap-stream)) nil)))))))
          (fn-node
           (let ((cap-stream (when capture-stdout-p (make-string-output-stream))))
             (let ((*pipe-output-stream* (or cap-stream *pipe-output-stream*))
                   (*pipe-input* (if stdin-string
                                     (make-string-input-stream stdin-string)
                                     *pipe-input*)))
               (with-lisp-redirections (redirects state)
                 (let ((code (call-shell-function fn-node args state)))
                   (setf (shell-last-status state) code)
                   (values code (when cap-stream (get-output-stream-string cap-stream)) nil))))))
          (t
           (multiple-value-bind (code out)
               (run-external-command argv assignments redirects state
                                     :stdin-string stdin-string
                                     :capture-stdout-p capture-stdout-p)
             (setf (shell-last-status state) code)
             (values code out nil))))))))

;;; Hybrid Byte / CLOS Pipelines

(defun pure-external-stage-p (node state)
  "Return T when NODE is a simple command targeting an external binary (not alias/defcmd/builtin/function/proc-subst)."
  (when (simple-command-node-p node)
    (let ((words (cmd-words node)))
      (when (and words
                 (not (some (lambda (w) (some #'proc-subst-part-p (word-parts w))) words)))
        (let* ((first-w (first words))
               (parts (word-parts first-w)))
          (when (and (= (length parts) 1) (literal-part-p (first parts)))
            (let ((name (part-text (first parts))))
              (and (not (has-glob-chars-p name))
                   (null (shell-alias state name))
                   (null (glish.defcmd:find-defcmd name))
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
                 (let ((rfd cap-rfd))
                   (setf cap-rfd nil)
                   (stream-fd-to-character-stream rfd *pipe-output-stream*)))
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

(defun defcmd-stage-p (node)
  "Return T when NODE is a simple command whose literal name matches a registered DEFCMD."
  (when (simple-command-node-p node)
    (let* ((ws (cmd-words node))
           (parts (and ws (word-parts (first ws)))))
      (and (= (length parts) 1)
           (literal-part-p (first parts))
           (not (null (glish.defcmd:find-defcmd (part-text (first parts)))))))))

(defun stage-supports-lisp-object-p (node)
  (or (lisp-statement-node-p node)
      (defcmd-stage-p node)))

(defun partition-pipeline-units (stages state)
  "Partition STAGES into concurrent execution units separated by OS pipe(2) channels.
Adjacent Lisp/defcmd stages are grouped into one :IN-PROCESS unit so live CL objects
flow between them with zero text serialization."
  (let ((units nil)
        (rest stages))
    (loop while rest
          do (let ((st (first rest)))
               (cond
                 ((pure-external-stage-p st state)
                  (push (cons :external (list st)) units)
                  (setf rest (rest rest)))
                 ((stage-supports-lisp-object-p st)
                  (let ((grp (list st)))
                    (setf rest (rest rest))
                    (loop while (and rest (stage-supports-lisp-object-p (first rest)))
                          do (push (first rest) grp)
                             (setf rest (rest rest)))
                    (push (cons :in-process (nreverse grp)) units)))
                 (t
                  (push (cons :in-process (list st)) units)
                  (setf rest (rest rest))))))
    (nreverse units)))

(defun run-in-process-unit (unit-stages state &key in-rfd out-wfd last-unit-p outer-in outer-out outer-err)
  "Execute one :IN-PROCESS unit (1+ Lisp/defcmd/builtin/function/compound stages).
Takes ownership of IN-RFD and OUT-WFD (if non-NIL) and closes them on return so upstream
receives SIGPIPE and downstream receives EOF promptly. Returns list of per-stage exit codes."
  (let ((in-stream nil)
        (out-stream nil)
        (raw-in-fd in-rfd)
        (raw-out-fd out-wfd)
        (ulen (length unit-stages))
        (statuses nil))
    (unwind-protect
         (progn
           (when raw-in-fd
             (setf in-stream (make-pipe-input-stream raw-in-fd)
                   raw-in-fd nil))
           (when raw-out-fd
             (setf out-stream (make-pipe-output-stream raw-out-fd)
                   raw-out-fd nil))
           (let ((*shell* state)
                 (*pipe-error-stream* outer-err)
                 (cur-kind (cond (in-stream :stream)
                                 (outer-in  :outer)
                                 (t         :none)))
                 (cur-payload (or in-stream outer-in)))
             (loop for stage in unit-stages
                   for j from 0
                   for last-in-unit-p = (= j (1- ulen))
                   for next-stage = (unless last-in-unit-p (nth (1+ j) unit-stages))
                   for next-is-lisp-p = (and next-stage (lisp-statement-node-p next-stage))
                   for stage-out = (when last-in-unit-p
                                     (if last-unit-p outer-out out-stream))
                   for stage-in-fd = (when (and (zerop j) in-stream (not (lisp-statement-node-p stage)))
                                       in-rfd)
                   do (unwind-protect
                           (cond
                             ((lisp-statement-node-p stage)
                              (let* ((in-val (case cur-kind
                                               (:stream cur-payload)
                                               (:outer cur-payload)
                                               (:lisp-value cur-payload)
                                               (:text (make-string-input-stream cur-payload))
                                               (otherwise nil)))
                                     (cap-stream (unless last-in-unit-p
                                                   (make-string-output-stream)))
                                     (status 0)
                                     (result nil))
                                (let ((*pipe-input* in-val)
                                      (*pipe-input-fd* nil)
                                      (*pipe-output-stream* (or cap-stream stage-out)))
                                  (with-lisp-redirections ((lisp-redirects stage) state)
                                    (handler-case
                                        (progn
                                          (setf result (eval-lisp-source (lisp-source stage)))
                                          (when last-in-unit-p
                                            (write-for-pipe result (current-output-stream))))
                                      (stream-error (e)
                                        (if (and out-stream (eq (stream-error-stream e) out-stream))
                                            (setf status (+ 128 glish.posix:+sigpipe+) result nil)
                                            (progn
                                              (format (current-error-stream) "glish: lisp error: ~A~%" e)
                                              (setf status 1 result nil))))
                                      (error (e)
                                        (format (current-error-stream) "glish: lisp error: ~A~%" e)
                                        (setf status 1 result nil)))))
                                (push status statuses)
                                (unless last-in-unit-p
                                  (let ((printed (if cap-stream (get-output-stream-string cap-stream) "")))
                                    (if (and (null result) (> (length printed) 0))
                                        (setf cur-kind :text cur-payload printed)
                                        (setf cur-kind :lisp-value cur-payload result))))))
                             ((simple-command-node-p stage)
                              (let* ((is-defcmd (defcmd-stage-p stage))
                                     (in-val (case cur-kind
                                               (:stream cur-payload)
                                               (:outer cur-payload)
                                               (:lisp-value cur-payload)
                                               (:text (make-string-input-stream cur-payload))
                                               (otherwise nil)))
                                     (in-str (when (and (eq cur-kind :lisp-value) (not is-defcmd))
                                               (stage-value->string cur-kind cur-payload)))
                                     (*pipe-input* (if in-str *pipe-input* in-val))
                                     (*pipe-input-fd* (if in-str nil stage-in-fd))
                                     (*pipe-output-stream* (if last-in-unit-p stage-out *pipe-output-stream*)))
                                (handler-case
                                    (multiple-value-bind (code out lisp-val)
                                        (eval-simple-command stage state
                                                             :stdin-string in-str
                                                             :capture-stdout-p (not last-in-unit-p)
                                                             :return-lisp-value-p (and (not last-in-unit-p)
                                                                                       (or next-is-lisp-p
                                                                                           (defcmd-stage-p next-stage))))
                                      (push code statuses)
                                      (unless last-in-unit-p
                                        (if lisp-val
                                            (setf cur-kind :lisp-value cur-payload lisp-val)
                                            (setf cur-kind :text cur-payload (or out "")))))
                                  (stream-error (e)
                                    (if (and out-stream (eq (stream-error-stream e) out-stream))
                                        (push (+ 128 glish.posix:+sigpipe+) statuses)
                                        (progn
                                          (format (current-error-stream) "glish: error: ~A~%" e)
                                          (push 1 statuses)))))))
                             (t
                              ;; Compound command as pipeline stage
                              (let* ((in-val (case cur-kind
                                               (:stream cur-payload)
                                               (:outer cur-payload)
                                               (:lisp-value (make-string-input-stream
                                                             (stage-value->string cur-kind cur-payload)))
                                               (:text (make-string-input-stream cur-payload))
                                               (otherwise nil)))
                                     (*pipe-input* in-val)
                                     (*pipe-input-fd* stage-in-fd)
                                     (*pipe-output-stream* stage-out))
                                (handler-case
                                    (push (eval-ast stage state) statuses)
                                  (stream-error (e)
                                    (if (and out-stream (eq (stream-error-stream e) out-stream))
                                        (push (+ 128 glish.posix:+sigpipe+) statuses)
                                        (progn
                                          (format (current-error-stream) "glish: error: ~A~%" e)
                                          (push 1 statuses))))))))
                        ;; Close incoming pipe immediately after stage 0 so upstream gets SIGPIPE at once
                        (when (and (zerop j) in-stream)
                          (ignore-errors (close in-stream))
                          (setf in-stream nil))))
             (nreverse statuses)))
      (when in-stream (ignore-errors (close in-stream)))
      (when raw-in-fd (ignore-errors (glish.posix:fd-close raw-in-fd)))
      (when out-stream (close-pipe-output-stream out-stream))
      (when raw-out-fd (ignore-errors (glish.posix:fd-close raw-out-fd))))))

(defun eval-hybrid-pipeline (stages state)
  "Run a pipeline containing external binaries, Lisp stages, builtins, functions, or compound commands.
Adjacent Lisp/defcmd stages pass live CLOS/CL objects with zero text serialization; all byte
boundaries run concurrently over real OS pipe(2) FDs so early-closing consumers trigger SIGPIPE
without unbounded buffering or deadlocks."
  (let* ((units (coerce (partition-pipeline-units stages state) 'simple-vector))
         (m (length units)))
    ;; Fast path: single :IN-PROCESS unit (pure Lisp/defcmd object pipeline — zero pipes/threads)
    (when (= m 1)
      (let ((ordered (run-in-process-unit (cdr (aref units 0)) state
                                          :last-unit-p t
                                          :outer-in *pipe-input*
                                          :outer-out *pipe-output-stream*
                                          :outer-err *pipe-error-stream*)))
        (return-from eval-hybrid-pipeline
          (if (getf (shell-options state) :pipefail)
              (or (find-if-not #'zerop ordered :from-end t) 0)
              (car (last ordered))))))
    ;; Multi-unit streaming pipeline connected by OS pipe(2) channels
    (let* ((pipes (make-array (1- m) :initial-element nil))
           (unit-pids (make-array m :initial-element nil))
           (unit-statuses (make-array m :initial-element nil))
           (last-unit (aref units (1- m)))
           (first-unit (aref units 0))
           (any-external-p (loop for u across units thereis (eq (car u) :external)))
           (cap-pipe nil)
           (err-pipe nil)
           (feed-pipe nil)
           (all-writers nil)
           (worker-threads nil)
           (writer-threads nil)
           (err-thread nil)
           (feed-thread nil))
      (unwind-protect
           (progn
             ;; Allocate OS pipes between adjacent units
             (loop for k from 0 below (1- m)
                   do (multiple-value-bind (rfd wfd) (glish.posix:make-pipe :cloexec-p t)
                        (setf (aref pipes k) (cons rfd wfd))))
             ;; Capture pipe when last unit is external and caller captures *pipe-output-stream*
             (when (and (eq (car last-unit) :external) (not (null *pipe-output-stream*)))
               (multiple-value-bind (rfd wfd) (glish.posix:make-pipe :cloexec-p t)
                 (setf cap-pipe (cons rfd wfd))))
             ;; Shared stderr pipe when any unit is external and caller captures *pipe-error-stream*
             (when (and any-external-p (not (null *pipe-error-stream*)))
               (multiple-value-bind (rfd wfd) (glish.posix:make-pipe :cloexec-p t)
                 (setf err-pipe (cons rfd wfd))))
             ;; Feeder pipe when first unit is external and enclosing *pipe-input* is bound
             (when (and (eq (car first-unit) :external) (not (null *pipe-input*)))
               (multiple-value-bind (rfd wfd) (glish.posix:make-pipe :cloexec-p t)
                 (setf feed-pipe (cons rfd wfd))))
             ;; 1. Spawn all :EXTERNAL units first so OS pipes have live consumers/producers
             (loop for k from 0 below m
                   for unit = (aref units k)
                   when (eq (car unit) :external)
                     do (let* ((stage (first (cdr unit)))
                               (assignments (loop for a in (cmd-assignments stage)
                                                  collect (cons (assignment-name a)
                                                                (expand-word-to-string (assignment-value a) state))))
                               (argv (expand-words (cmd-words stage) state)))
                          (multiple-value-bind (redir-actions cleanup-fds writers)
                              (build-external-redirections (cmd-redirects stage) state)
                            (let ((fd-actions nil))
                              (cond
                                ((> k 0)
                                 (push (list :dup2 (car (aref pipes (1- k))) 0) fd-actions))
                                (feed-pipe
                                 (push (list :dup2 (car feed-pipe) 0) fd-actions)))
                              (cond
                                ((< k (1- m))
                                 (push (list :dup2 (cdr (aref pipes k)) 1) fd-actions))
                                (cap-pipe
                                 (push (list :dup2 (cdr cap-pipe) 1) fd-actions)))
                              (when err-pipe
                                (push (list :dup2 (cdr err-pipe) 2) fd-actions))
                              (setf fd-actions (append (nreverse fd-actions) redir-actions))
                              (handler-case
                                  (let ((pid (glish.posix:spawn-process
                                              argv
                                              :env (exported-env-list state assignments)
                                              :cwd (shell-cwd state)
                                              :pgid 0
                                              :set-pgid-p nil
                                              :fd-actions fd-actions
                                              :search-path-p t
                                              :reset-signals-p t)))
                                    (setf (aref unit-pids k) pid))
                                (glish.posix:posix-error (e)
                                  (format (current-error-stream) "glish: ~A: ~A~%"
                                          (first argv) (glish.posix:posix-error-message e))
                                  (setf (aref unit-statuses k)
                                        (list (if (= (glish.posix:posix-error-errno e) 2) 127 126)))))
                              (dolist (fd cleanup-fds) (ignore-errors (glish.posix:fd-close fd)))
                              (setf all-writers (nconc all-writers writers))))))
             ;; 2. Close parent copies of all FDs bound to external children
             (loop for k from 0 below m
                   when (eq (car (aref units k)) :external)
                     do (when (> k 0)
                          (let ((p (aref pipes (1- k))))
                            (when (car p)
                              (ignore-errors (glish.posix:fd-close (car p)))
                              (setf (car p) nil))))
                        (when (< k (1- m))
                          (let ((p (aref pipes k)))
                            (when (cdr p)
                              (ignore-errors (glish.posix:fd-close (cdr p)))
                              (setf (cdr p) nil)))))
             (when (and cap-pipe (cdr cap-pipe))
               (ignore-errors (glish.posix:fd-close (cdr cap-pipe)))
               (setf (cdr cap-pipe) nil))
             (when (and err-pipe (cdr err-pipe))
               (ignore-errors (glish.posix:fd-close (cdr err-pipe)))
               (setf (cdr err-pipe) nil))
             (when (and feed-pipe (car feed-pipe))
               (ignore-errors (glish.posix:fd-close (car feed-pipe)))
               (setf (car feed-pipe) nil))
             ;; 3. Start auxiliary writer/stderr/feeder threads
             (setf writer-threads (start-pipe-writers all-writers)
                   all-writers nil)
             (when (and err-pipe (car err-pipe))
               (let ((efd (car err-pipe))
                     (estream *pipe-error-stream*))
                 (setf (car err-pipe) nil)
                 (setf err-thread
                       (sb-thread:make-thread
                        (lambda () (stream-fd-to-character-stream efd estream))
                        :name "glish-hybrid-err"))))
             (when (and feed-pipe (cdr feed-pipe))
               (let ((wfd (cdr feed-pipe))
                     (in-val *pipe-input*))
                 (setf (cdr feed-pipe) nil)
                 (setf feed-thread
                       (sb-thread:make-thread
                        (lambda () (pump-input-to-fd in-val wfd))
                        :name "glish-hybrid-feed"))))
             ;; 4. Launch intermediate :IN-PROCESS units (k < m-1) concurrently in threads
             (loop for k from 0 below (1- m)
                   for unit = (aref units k)
                   when (eq (car unit) :in-process)
                     do (let ((idx k)
                              (ustages (cdr unit))
                              (ustate (clone-shell-state state))
                              (in-fd (when (> k 0)
                                       (let ((p (aref pipes (1- k))))
                                         (prog1 (car p) (setf (car p) nil)))))
                              (out-fd (let ((p (aref pipes k)))
                                        (prog1 (cdr p) (setf (cdr p) nil))))
                              (o-in (when (zerop k) *pipe-input*))
                              (o-err *pipe-error-stream*))
                          (push (sb-thread:make-thread
                                 (lambda ()
                                   (handler-case
                                       (setf (aref unit-statuses idx)
                                             (run-in-process-unit ustages ustate
                                                                  :in-rfd in-fd
                                                                  :out-wfd out-fd
                                                                  :last-unit-p nil
                                                                  :outer-in o-in
                                                                  :outer-out nil
                                                                  :outer-err o-err))
                                     (error (e)
                                       (ignore-errors
                                         (format (or o-err *error-output*) "glish: error: ~A~%" e))
                                       (setf (aref unit-statuses idx) (list 1)))))
                                 :name "glish-hybrid-stage")
                                worker-threads)))
             ;; 5. Run the final unit (or drain captured stdout from final external unit) on main thread
             (cond
               ((eq (car last-unit) :in-process)
                (let* ((p (aref pipes (- m 2)))
                       (in-fd (prog1 (car p) (setf (car p) nil))))
                  (setf (aref unit-statuses (1- m))
                        (run-in-process-unit (cdr last-unit) state
                                             :in-rfd in-fd
                                             :out-wfd nil
                                             :last-unit-p t
                                             :outer-in nil
                                             :outer-out *pipe-output-stream*
                                             :outer-err *pipe-error-stream*))))
               ((and cap-pipe (car cap-pipe))
                (let ((rfd (car cap-pipe)))
                  (setf (car cap-pipe) nil)
                  (stream-fd-to-character-stream rfd *pipe-output-stream*))))
             ;; 6. Join all worker/auxiliary threads and reap all external child PIDs
             (dolist (th worker-threads) (sb-thread:join-thread th))
             (dolist (th writer-threads) (sb-thread:join-thread th))
             (when feed-thread (sb-thread:join-thread feed-thread))
             (when err-thread (sb-thread:join-thread err-thread))
             (loop for k from 0 below m
                   for pid = (aref unit-pids k)
                   when pid
                     do (setf (aref unit-statuses k)
                              (list (wait-status-to-exit-code (glish.posix:wait-pid pid)))))
             ;; 7. Combine statuses according to pipefail option
             (let ((ordered (loop for k from 0 below m
                                  append (aref unit-statuses k))))
               (if (getf (shell-options state) :pipefail)
                   (or (find-if-not #'zerop ordered :from-end t) 0)
                   (or (car (last ordered)) 0))))
        ;; Cleanup any FDs not yet closed/transferred (e.g. if an error occurred mid-setup)
        (loop for p across pipes
              when p
                do (when (car p) (ignore-errors (glish.posix:fd-close (car p))))
                   (when (cdr p) (ignore-errors (glish.posix:fd-close (cdr p)))))
        (when cap-pipe
          (when (car cap-pipe) (ignore-errors (glish.posix:fd-close (car cap-pipe))))
          (when (cdr cap-pipe) (ignore-errors (glish.posix:fd-close (cdr cap-pipe)))))
        (when err-pipe
          (when (car err-pipe) (ignore-errors (glish.posix:fd-close (car err-pipe))))
          (when (cdr err-pipe) (ignore-errors (glish.posix:fd-close (cdr err-pipe)))))
        (when feed-pipe
          (when (car feed-pipe) (ignore-errors (glish.posix:fd-close (car feed-pipe))))
          (when (cdr feed-pipe) (ignore-errors (glish.posix:fd-close (cdr feed-pipe)))))
        (dolist (w all-writers) (ignore-errors (glish.posix:fd-close (car w))))))))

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
       (let ((status 0))
         (with-lisp-redirections ((lisp-redirects node) state)
           (let ((glish.restarts:*restart-output-stream* (current-error-stream)))
             (multiple-value-bind (val outcome)
                 (glish.restarts:with-shell-restarts (:context "lisp error")
                   (eval-lisp-source (lisp-source node)))
               (if (eq outcome :aborted)
                   (setf status 1)
                   (write-for-pipe val (current-output-stream))))))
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
      ((ext-test-node-p node)
       (with-lisp-redirections ((ext-test-redirects node) state)
         (let ((ok (eval-ext-test-tokens (ext-test-tokens node) state)))
           (setf (shell-last-status state) (if ok 0 1))
           (if ok 0 1))))
      (t
       (error "Unsupported AST node: ~S" node)))))

;;; Extended Test Evaluator for [[ ... ]] (glob ==, POSIX ERE =~, &&, ||, !, file/int ops)

(defun ext-tok-text (item state)
  (if (eq (car item) :op)
      (cdr item)
      (expand-word-to-string (cdr item) state)))

(defun ext-tok-op-p (item str)
  (or (and (eq (car item) :op) (string= (cdr item) str))
      (and (eq (car item) :word)
           (let ((parts (word-parts (cdr item))))
             (and (= (length parts) 1)
                  (literal-part-p (first parts))
                  (string= (part-text (first parts)) str))))))

(defun eval-ext-test-tokens (tokens state)
  (let ((vec (coerce tokens 'simple-vector))
        (pos 0))
    (labels ((peek () (when (< pos (length vec)) (aref vec pos)))
             (adv () (prog1 (aref vec pos) (incf pos)))
             (parse-or ()
               (let ((v (parse-and)))
                 (loop while (and (peek) (ext-tok-op-p (peek) "||"))
                       do (adv) (let ((r (parse-and))) (setf v (or v r))))
                 v))
             (parse-and ()
               (let ((v (parse-not)))
                 (loop while (and (peek) (ext-tok-op-p (peek) "&&"))
                       do (adv) (let ((r (parse-not))) (setf v (and v r))))
                 v))
             (parse-not ()
               (if (and (peek) (ext-tok-op-p (peek) "!"))
                   (progn (adv) (not (parse-not)))
                   (parse-primary)))
             (parse-primary ()
               (let ((tok (peek)))
                 (cond
                   ((null tok) nil)
                   ((ext-tok-op-p tok "(")
                    (adv)
                    (let ((v (parse-or)))
                      (when (and (peek) (ext-tok-op-p (peek) ")")) (adv))
                      v))
                   ;; Unary operators
                   ((and (< (1+ pos) (length vec))
                         (member (ext-tok-text tok state)
                                 '("-z" "-n" "-e" "-f" "-d" "-s" "-r" "-w" "-x")
                                 :test #'string=)
                         (not (and (< (+ pos 2) (length vec))
                                   (member (ext-tok-text (aref vec (1+ pos)) state)
                                           '("=" "==" "!=" "=~" "<" ">" "-eq" "-ne" "-lt" "-le" "-gt" "-ge")
                                           :test #'string=))))
                    (let* ((op (ext-tok-text (adv) state))
                           (arg (ext-tok-text (adv) state)))
                      (cond
                        ((string= op "-z") (zerop (length arg)))
                        ((string= op "-n") (> (length arg) 0))
                        (t
                         (let ((st (handler-case (sb-posix:stat (resolve-path arg state))
                                     (error () nil))))
                           (and st
                                (cond
                                  ((string= op "-e") t)
                                  ((string= op "-f") (sb-posix:s-isreg (sb-posix:stat-mode st)))
                                  ((string= op "-d") (sb-posix:s-isdir (sb-posix:stat-mode st)))
                                  ((string= op "-s") (> (sb-posix:stat-size st) 0))
                                  ((string= op "-r") (not (zerop (logand (sb-posix:stat-mode st) #o444))))
                                  ((string= op "-w") (not (zerop (logand (sb-posix:stat-mode st) #o222))))
                                  ((string= op "-x") (not (zerop (logand (sb-posix:stat-mode st) #o111)))))))))))
                   ;; Binary operators
                   ((and (< (+ pos 2) (length vec))
                         (member (ext-tok-text (aref vec (1+ pos)) state)
                                 '("=" "==" "!=" "=~" "<" ">" "-eq" "-ne" "-lt" "-le" "-gt" "-ge")
                                 :test #'string=))
                    (let* ((lhs (ext-tok-text (adv) state))
                           (op  (ext-tok-text (adv) state))
                           (rhs-tok (adv))
                           (rhs (ext-tok-text rhs-tok state))
                           (rhs-quoted-p (and (eq (car rhs-tok) :word)
                                              (some (lambda (p) (or (single-quoted-part-p p)
                                                                    (double-quoted-part-p p)))
                                                    (word-parts (cdr rhs-tok))))))
                      (cond
                        ((or (string= op "=") (string= op "=="))
                         (if rhs-quoted-p (string= lhs rhs) (glob-match-p rhs lhs)))
                        ((string= op "!=")
                         (not (if rhs-quoted-p (string= lhs rhs) (glob-match-p rhs lhs))))
                        ((string= op "=~")
                         (handler-case (glish.posix:regex-match-p rhs lhs)
                           (error () nil)))
                        ((string= op "<") (string< lhs rhs))
                        ((string= op ">") (string> lhs rhs))
                        (t
                         (let ((na (or (ignore-errors (parse-integer lhs)) 0))
                               (nb (or (ignore-errors (parse-integer rhs)) 0)))
                           (cond
                             ((string= op "-eq") (= na nb))
                             ((string= op "-ne") (/= na nb))
                             ((string= op "-lt") (< na nb))
                             ((string= op "-le") (<= na nb))
                             ((string= op "-gt") (> na nb))
                             ((string= op "-ge") (>= na nb))))))))
                   ;; Single word: true iff non-empty
                   (t (> (length (ext-tok-text (adv) state)) 0))))))
      (parse-or))))

(defun eval-string (input &optional (state (or *shell* (make-shell-state))))
  "Parse and evaluate INPUT string in STATE, returning its integer exit status."
  (let ((*shell* state))
    (let ((ast (glish.parser:parse-input input)))
      (if ast
          (eval-ast ast state)
          (shell-last-status state)))))
