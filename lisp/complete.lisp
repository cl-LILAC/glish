;;;; complete.lisp — Context-aware tab completion (Lisp symbols, commands, $vars, paths)

(in-package #:glish.complete)

(defconstant +lambda-char+ (code-char #x03BB))

(defstruct (completion-result (:conc-name completion-))
  (start         0     :type fixnum)
  (end           0     :type fixnum)
  (candidates    nil   :type list) ; legacy list of insertion strings
  (items         #()   :type simple-vector) ; metadata in the same order
  (common-prefix ""    :type string)
  (kind          :path :type keyword)) ; :lisp, :command, :var, :path

(defun compute-common-prefix (strings)
  (cond
    ((null strings) "")
    ((null (rest strings)) (first strings))
    (t
     (let* ((first-s (first strings))
            (limit (length first-s)))
       (dolist (s (rest strings))
         (let ((k (or (mismatch first-s s :end1 limit) (min limit (length s)))))
           (setf limit (min limit k))))
       (subseq first-s 0 limit)))))

(defun completion-from-items (start end kind items)
  "Deduplicate by insertion text before sorting, preserving provider priority."
  (let* ((seen (make-hash-table :test 'equal))
         (unique (loop for item in items
                       for text = (candidate-text item)
                       ;; Never insert a terminal control sequence from a filename,
                       ;; command registry or Lisp symbol into the editable buffer.
                       unless (or (zerop (length text)) (gethash text seen)
                                  (some (lambda (c) (eq :cc (sb-unicode:general-category c))) text))
                         collect item and do (setf (gethash text seen) t)))
         (sorted (sort unique #'string< :key #'candidate-text))
         (strings (mapcar #'candidate-text sorted)))
    (make-completion-result :start start :end end :kind kind
                            :items (coerce sorted 'simple-vector)
                            :candidates strings :common-prefix (compute-common-prefix strings))))

;;; Context detection

(defun inside-quasiquote-lisp-p (text cursor)
  "Return T if CURSOR lies inside an unclosed ,(...), λ(...), ,@(...), or λ@(...) form."
  (let ((i 0)
        (limit (min cursor (length text)))
        (in-sq nil)
        (in-dq nil)
        (lisp-depth 0))
    (loop while (< i limit)
          do (let ((c (char text i)))
               (cond
                 ((> lisp-depth 0)
                  (cond
                    ((char= c #\\) (incf i 2))
                    ((char= c #\")
                     (incf i)
                     (loop while (< i limit)
                           do (let ((sc (char text i)))
                                (incf i)
                                (cond
                                  ((char= sc #\\) (when (< i limit) (incf i)))
                                  ((char= sc #\") (return))))))
                    ((char= c #\() (incf lisp-depth) (incf i))
                    ((char= c #\)) (decf lisp-depth) (incf i))
                    (t (incf i))))
                 (in-sq
                  (when (char= c #\') (setf in-sq nil))
                  (incf i))
                 (in-dq
                  (cond
                    ((char= c #\\) (incf i 2))
                    ((char= c #\") (setf in-dq nil) (incf i))
                    ((and (or (char= c #\,) (char= c +lambda-char+))
                          (< (1+ i) limit)
                          (char= (char text (1+ i)) #\())
                     (setf lisp-depth 1) (incf i 2))
                    ((and (or (char= c #\,) (char= c +lambda-char+))
                          (< (+ i 2) limit)
                          (char= (char text (1+ i)) #\@)
                          (char= (char text (+ i 2)) #\())
                     (setf lisp-depth 1) (incf i 3))
                    (t (incf i))))
                 (t
                  (cond
                    ((char= c #\\) (incf i 2))
                    ((char= c #\') (setf in-sq t) (incf i))
                    ((char= c #\") (setf in-dq t) (incf i))
                    ((and (or (char= c #\,) (char= c +lambda-char+))
                          (< (1+ i) limit)
                          (char= (char text (1+ i)) #\())
                     (setf lisp-depth 1) (incf i 2))
                    ((and (or (char= c #\,) (char= c +lambda-char+))
                          (< (+ i 2) limit)
                          (char= (char text (1+ i)) #\@)
                          (char= (char text (+ i 2)) #\())
                     (setf lisp-depth 1) (incf i 3))
                    (t (incf i)))))))
    (> lisp-depth 0)))

(defun lisp-sym-char-p (c)
  (and (not (member c '(#\Space #\Tab #\Newline #\Return #\( #\) #\" #\' #\` #\, #\;)))
       (char/= c +lambda-char+)))

(defun complete-lisp-symbol (text cursor)
  "Complete a Common Lisp symbol or package-qualified symbol ending at CURSOR."
  (let ((start cursor))
    (loop while (and (> start 0) (lisp-sym-char-p (char text (1- start))))
          do (decf start))
    ;; Include the opening quote when replacing a registry string key.
    (let* ((quoted (and (plusp start) (char= #\" (char text (1- start)))))
           (dispatcher (dispatcher-package text (if quoted (1- start) start))))
      (when (and dispatcher quoted) (decf start))
      (let ((end (if (and dispatcher quoted (< cursor (length text))
                          (char= #\" (char text cursor)))
                     (1+ cursor) cursor)))
        (completion-from-items start end :lisp (lisp-candidates text start cursor dispatcher))))))

;;; Shell word boundary & command-position detection

(defun shell-word-break-p (c)
  (member c '(#\Space #\Tab #\Newline #\Return #\| #\& #\; #\( #\) #\< #\>)))

(defun find-shell-word-start (text cursor)
  (let ((i cursor))
    (loop while (and (> i 0) (not (shell-word-break-p (char text (1- i)))))
          do (decf i))
    i))

(defun preceding-words (text start)
  "Return the current simple command's words and whether a redirect needs a path.
Only tokenize finished words. Quoted or dynamic operands count as one, without
evaluating any substitutions, Lisp or shell code."
  (let ((words nil) (redirect nil))
    (handler-case
        (dolist (tok (glish.parser:tokenize (subseq text 0 start)))
          (let ((type (glish.parser:token-type tok))
                (value (glish.parser:token-value tok)))
            (cond ((eq type :word)
                   (cond (redirect (setf redirect nil))
                         ((and (null words) (glish.parser::split-assignment-word value)))
                         (t (push (or (glish.parser::word-literal-string value) "") words))))
                  ((glish.parser::redir-token-op type) (setf redirect t))
                  ((member type '(:pipe :amp :and-if :or-if :semi :newline :lparen :rparen :dsemi))
                   (setf words nil redirect nil)))))
      (glish.ast:glish-parse-error () (return-from preceding-words (values nil t))))
    (values (nreverse words) redirect)))

(defun complete-variable (text start cursor state)
  (let* ((token (subseq text start cursor))
         (braced (and (> (length token) 1) (char= #\{ (char token 1))))
         (prefix (subseq token (if braced 2 1)))
         (items nil))
    (when state
      (dolist (table (cons (glish.env::shell-vars-table state)
                           (glish.env::shell-local-scopes state)))
        (loop for name being the hash-keys of table
              when (and (prefix-p prefix name) (nth-value 1 (glish.env:shell-var state name)))
                do (push (make-candidate
                          :text (if braced (format nil "$~C~A}" #\{ name) (concatenate 'string "$" name))
                          :kind :var :source "GLISH.ENV"
                          :doc (if (gethash name (glish.env::shell-exported-table state))
                                   "Exported environment variable." "Shell variable."))
                         items))))
    (completion-from-items start (if (and braced (< cursor (length text))
                                          (char= (char text cursor) #\}))
                                     (1+ cursor) cursor)
                           :var items)))

(defun path-candidates (text word-start cursor state)
  (let* ((raw (subseq text word-start cursor))
         (home (or (and state (glish.env:shell-var state "HOME"))
                   (glish.posix:shell-getenv "HOME")
                   "/"))
         (tilde-p (and (>= (length raw) 2) (char= (char raw 0) #\~) (char= (char raw 1) #\/)))
         (expanded (if tilde-p (concatenate 'string home (subseq raw 1)) raw))
         (slash (position #\/ expanded :from-end t))
         (dir-part (if slash (subseq expanded 0 (1+ slash)) ""))
         (base-prefix (if slash (subseq expanded (1+ slash)) expanded))
         (disp-prefix (if slash
                          (if tilde-p
                              (subseq raw 0 (1+ (position #\/ raw :from-end t)))
                              dir-part)
                          ""))
         (cwd (or (and state (glish.env:shell-cwd state)) (glish.posix:shell-getcwd)))
         (fs-dir (cond
                   ((zerop (length dir-part)) cwd)
                   ((char= (char dir-part 0) #\/) dir-part)
                   (t (glish.eval::join-path cwd dir-part))))
         (show-dot-p (and (> (length base-prefix) 0) (char= (char base-prefix 0) #\.)))
         (blen (length base-prefix))
         (cands nil))
    (dolist (entry (glish.eval::list-dir-entries fs-dir))
      (when (and (or show-dot-p (char/= (char entry 0) #\.))
                 (>= (length entry) blen)
                 (string= entry base-prefix :end1 blen))
        (let* ((full-fs (glish.eval::join-path fs-dir entry))
               (suffix (if (glish.eval::path-is-dir-p full-fs) "/" "")))
          (push (make-candidate :text (concatenate 'string disp-prefix entry suffix)
                                :kind :path :source fs-dir
                                :doc (if (plusp (length suffix)) "Directory." "File."))
                cands))))
    cands))

(defun complete-input (text cursor state &key lisp-mode-p)
  "Compute context-aware completion candidates at CURSOR in TEXT."
  (let ((end (max 0 (min cursor (length text)))))
    (when (or lisp-mode-p (inside-quasiquote-lisp-p text end))
      (return-from complete-input (complete-lisp-symbol text end)))
    (let* ((start (find-shell-word-start text end))
           (word (subseq text start end)))
      (when (or (prefix-p "$" word) (prefix-p "\"$" word))
        (return-from complete-input
          (complete-variable text (if (char= #\" (char word 0)) (1+ start) start) end state)))
      (multiple-value-bind (words redirect) (preceding-words text start)
        (let ((entry (and words (not redirect) (glish.defcmd:find-defcmd (first words)))))
          (flet ((paths () (path-candidates text start end state)))
            (cond
              ((and (null words) (not redirect) (not (find #\/ word)) (not (prefix-p "~" word)))
               (completion-from-items start end :command (command-candidates word state)))
              (entry
               (multiple-value-bind (items paths-p) (defcmd-arguments entry (rest words) word)
                 (completion-from-items start end (if items :command :path)
                                        (if (and paths-p (or (null items) (zerop (length word))))
                                            (nconc items (paths)) items))))
              (t (completion-from-items start end :path (paths))))))))))
