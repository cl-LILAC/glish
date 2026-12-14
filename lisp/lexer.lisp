;;;; lexer.lisp — Shell + Quasiquote ,( / λ( tokenizer with heredoc support

(in-package #:glish.parser)

(defconstant +lambda-char+ (code-char #x03BB)) ; λ

(defstruct token
  (type     :eof :type keyword)
  (value    nil)
  (position 0    :type fixnum)
  (line     1    :type fixnum)
  (column   1    :type fixnum))

(defstruct lexer
  (input    ""  :type string)
  (len      0   :type fixnum)
  (pos      0   :type fixnum)
  (line     1   :type fixnum)
  (column   1   :type fixnum)
  (pending-heredocs nil)) ; list of (token-to-fill delim strip-tabs-p quoted-p)

(defun lex-eof-p (lx)
  (>= (lexer-pos lx) (lexer-len lx)))

(defun lex-peek (lx &optional (offset 0))
  (let ((idx (+ (lexer-pos lx) offset)))
    (when (< idx (lexer-len lx))
      (char (lexer-input lx) idx))))

(defun lex-advance (lx)
  (when (< (lexer-pos lx) (lexer-len lx))
    (let ((c (char (lexer-input lx) (lexer-pos lx))))
      (incf (lexer-pos lx))
      (if (char= c #\Newline)
          (progn (incf (lexer-line lx)) (setf (lexer-column lx) 1))
          (incf (lexer-column lx)))
      c)))

(defun lex-error (lx message &optional (pos (lexer-pos lx)) (line (lexer-line lx)) (col (lexer-column lx)))
  (error 'glish-parse-error :message message :position pos :line line :column col))

(defun lex-incomplete (lx reason message &optional (pos (lexer-pos lx)) (line (lexer-line lx)) (col (lexer-column lx)))
  (error 'incomplete-input-error :reason reason :message message :position pos :line line :column col))

(defun lisp-trigger-kind (lx)
  "Check whether current position starts ,(...), λ(...), ,@(...), or λ@(...).
Returns NIL, :eval (consumes 1 char before '('), or :splice (consumes 2 chars before '(')."
  (let ((c0 (lex-peek lx 0)))
    (when (and c0 (or (char= c0 #\,) (char= c0 +lambda-char+)))
      (let ((c1 (lex-peek lx 1))
            (c2 (lex-peek lx 2)))
        (cond
          ((and c1 (char= c1 #\()) :eval)
          ((and c1 (char= c1 #\@) c2 (char= c2 #\()) :splice)
          (t nil))))))

(defun scan-balanced-lisp-sexp (lx)
  "Scan a balanced Common Lisp S-expression starting at '('. Returns the raw string \"(...)\"."
  (let ((start-pos (lexer-pos lx))
        (start-line (lexer-line lx))
        (start-col (lexer-column lx))
        (depth 0))
    (unless (eql (lex-peek lx) #\()
      (lex-error lx "Expected '(' to start Lisp expression"))
    (lex-advance lx)
    (setf depth 1)
    (loop while (> depth 0)
          do (when (lex-eof-p lx)
               (lex-incomplete lx :unclosed-lisp "Unclosed Lisp expression"
                               start-pos start-line start-col))
             (let ((c (lex-peek lx)))
               (cond
                 ((char= c #\()
                  (lex-advance lx)
                  (incf depth))
                 ((char= c #\))
                  (lex-advance lx)
                  (decf depth))
                 ((char= c #\")
                  ;; Lisp string literal
                  (lex-advance lx)
                  (loop
                    (when (lex-eof-p lx)
                      (lex-incomplete lx :unclosed-lisp "Unclosed string inside Lisp expression"
                                      start-pos start-line start-col))
                    (let ((sc (lex-advance lx)))
                      (cond
                        ((char= sc #\\)
                         (when (lex-eof-p lx)
                           (lex-incomplete lx :unclosed-lisp "Unclosed escape inside Lisp string"
                                           start-pos start-line start-col))
                         (lex-advance lx))
                        ((char= sc #\") (return))))))
                 ((char= c #\|)
                  ;; Bar-quoted Lisp symbol |...|
                  (lex-advance lx)
                  (loop
                    (when (lex-eof-p lx)
                      (lex-incomplete lx :unclosed-lisp "Unclosed |...| symbol inside Lisp expression"
                                      start-pos start-line start-col))
                    (let ((bc (lex-advance lx)))
                      (cond
                        ((char= bc #\\)
                         (unless (lex-eof-p lx) (lex-advance lx)))
                        ((char= bc #\|) (return))))))
                 ((char= c #\;)
                  ;; Lisp line comment
                  (loop while (and (not (lex-eof-p lx)) (char/= (lex-peek lx) #\Newline))
                        do (lex-advance lx)))
                 ((char= c #\#)
                  (lex-advance lx)
                  (let ((next (lex-peek lx)))
                    (cond
                      ((eql next #\\)
                       ;; Character literal #\x or #\Space or #\(
                       (lex-advance lx)
                       (unless (lex-eof-p lx)
                         (lex-advance lx)))
                      ((eql next #\|)
                       ;; Nested block comment #| ... |#
                       (lex-advance lx)
                       (let ((bdepth 1))
                         (loop while (> bdepth 0)
                               do (when (lex-eof-p lx)
                                    (lex-incomplete lx :unclosed-lisp
                                                    "Unclosed #|...|# block comment inside Lisp expression"
                                                    start-pos start-line start-col))
                                  (let ((bc (lex-advance lx)))
                                    (cond
                                      ((and (char= bc #\#) (eql (lex-peek lx) #\|))
                                       (lex-advance lx)
                                       (incf bdepth))
                                      ((and (char= bc #\|) (eql (lex-peek lx) #\#))
                                       (lex-advance lx)
                                       (decf bdepth))))))))))
                 ((char= c #\\)
                  ;; Single-character escape in Lisp symbol
                  (lex-advance lx)
                  (unless (lex-eof-p lx) (lex-advance lx)))
                 (t
                  (lex-advance lx)))))
    (subseq (lexer-input lx) start-pos (lexer-pos lx))))

(defun scan-lisp-part (lx kind)
  "Consume , / λ (and optional @) and scan balanced Lisp form."
  (lex-advance lx) ; , or λ
  (when (eq kind :splice)
    (lex-advance lx)) ; @
  (let ((src (scan-balanced-lisp-sexp lx)))
    (if (eq kind :splice)
        (make-lisp-splice-part :source src)
        (make-lisp-eval-part :source src))))

;;; Quoting & Expansion scanners

(defun scan-single-quoted (lx)
  (let ((sp (lexer-pos lx)) (sl (lexer-line lx)) (sc (lexer-column lx)))
    (lex-advance lx) ; opening '
    (let ((start (lexer-pos lx)))
      (loop
        (when (lex-eof-p lx)
          (lex-incomplete lx :unclosed-quote "Unclosed single quote" sp sl sc))
        (if (char= (lex-peek lx) #\')
            (let ((text (subseq (lexer-input lx) start (lexer-pos lx))))
              (lex-advance lx)
              (return (make-single-quoted-part :text text)))
            (lex-advance lx))))))

(defun hex-digit-val (c)
  (and c (digit-char-p c 16)))

(defun scan-ansi-c-quoted (lx)
  "Scan $'...' ANSI-C quoted string."
  (let ((sp (lexer-pos lx)) (sl (lexer-line lx)) (sc (lexer-column lx)))
    (lex-advance lx) ; $
    (lex-advance lx) ; '
    (let ((out (make-string-output-stream)))
      (loop
        (when (lex-eof-p lx)
          (lex-incomplete lx :unclosed-quote "Unclosed $'...' quote" sp sl sc))
        (let ((c (lex-advance lx)))
          (cond
            ((char= c #\')
             (return (make-ansi-c-quoted-part :text (get-output-stream-string out))))
            ((char= c #\\)
             (when (lex-eof-p lx)
               (lex-incomplete lx :unclosed-quote "Unclosed escape in $'...' quote" sp sl sc))
             (let ((e (lex-advance lx)))
               (case e
                 (#\n (write-char #\Newline out))
                 (#\t (write-char #\Tab out))
                 (#\r (write-char #\Return out))
                 (#\\ (write-char #\\ out))
                 (#\' (write-char #\' out))
                 (#\" (write-char #\" out))
                 (#\a (write-char (code-char 7) out))
                 (#\b (write-char #\Backspace out))
                 (#\e (write-char (code-char 27) out))
                 (#\f (write-char #\Page out))
                 (#\v (write-char (code-char 11) out))
                 (#\x
                  (let ((v 0) (cnt 0))
                    (loop while (and (< cnt 2) (hex-digit-val (lex-peek lx)))
                          do (setf v (+ (* v 16) (hex-digit-val (lex-advance lx))))
                             (incf cnt))
                    (write-char (code-char v) out)))
                 (#\u
                  (let ((v 0) (cnt 0))
                    (loop while (and (< cnt 4) (hex-digit-val (lex-peek lx)))
                          do (setf v (+ (* v 16) (hex-digit-val (lex-advance lx))))
                             (incf cnt))
                    (write-char (code-char v) out)))
                 (otherwise
                  (write-char #\\ out)
                  (write-char e out)))))
            (t (write-char c out))))))))

(defun var-name-start-p (c)
  (and c (or (alpha-char-p c) (char= c #\_))))

(defun var-name-char-p (c)
  (and c (or (alphanumericp c) (char= c #\_))))

(defun special-var-char-p (c)
  (and c (member c '(#\? #\$ #\! #\# #\@ #\* #\- #\0 #\1 #\2 #\3 #\4 #\5 #\6 #\7 #\8 #\9))))

(defun scan-cmd-subst-source (lx)
  "Starting at '(', scan balanced shell command substitution $(...) and return inner source."
  (let ((sp (lexer-pos lx)) (sl (lexer-line lx)) (sc (lexer-column lx))
        (depth 1))
    (lex-advance lx) ; '('
    (let ((start (lexer-pos lx)))
      (loop while (> depth 0)
            do (when (lex-eof-p lx)
                 (lex-incomplete lx :unclosed-subst "Unclosed $(...) command substitution"
                                 sp sl sc))
               (let ((c (lex-peek lx)))
                 (cond
                   ((char= c #\\)
                    (lex-advance lx)
                    (unless (lex-eof-p lx) (lex-advance lx)))
                   ((char= c #\')
                    (scan-single-quoted lx))
                   ((char= c #\")
                    (lex-advance lx)
                    (loop
                      (when (lex-eof-p lx)
                        (lex-incomplete lx :unclosed-quote "Unclosed quote inside $(...)" sp sl sc))
                      (let ((dc (lex-advance lx)))
                        (cond
                          ((char= dc #\\) (unless (lex-eof-p lx) (lex-advance lx)))
                          ((char= dc #\") (return))))))
                   ((and (lisp-trigger-kind lx))
                    (scan-lisp-part lx (lisp-trigger-kind lx)))
                   ((char= c #\()
                    (lex-advance lx)
                    (incf depth))
                   ((char= c #\))
                    (decf depth)
                    (if (zerop depth)
                        (let ((inner (subseq (lexer-input lx) start (lexer-pos lx))))
                          (lex-advance lx)
                          (return-from scan-cmd-subst-source inner))
                        (lex-advance lx)))
                   (t (lex-advance lx))))))))

(defun scan-braced-var-ref (lx)
  "Scan ${...} parameter expansion starting just after '${'."
  (let ((sp (lexer-pos lx)) (sl (lexer-line lx)) (sc (lexer-column lx))
        (length-op nil))
    (when (and (eql (lex-peek lx) #\#)
               (not (eql (lex-peek lx 1) #\})))
      (setf length-op t)
      (lex-advance lx))
    (let ((name
            (cond
              ((special-var-char-p (lex-peek lx))
               (string (lex-advance lx)))
              ((var-name-start-p (lex-peek lx))
               (let ((st (lexer-pos lx)))
                 (loop while (var-name-char-p (lex-peek lx)) do (lex-advance lx))
                 (subseq (lexer-input lx) st (lexer-pos lx))))
              (t (lex-error lx "Invalid variable name inside ${...}" sp sl sc)))))
      (when length-op
        (unless (eql (lex-peek lx) #\})
          (lex-error lx "Expected '}' after ${#name}" sp sl sc))
        (lex-advance lx)
        (return-from scan-braced-var-ref (make-var-ref-part :name name :op :length)))
      (when (eql (lex-peek lx) #\})
        (lex-advance lx)
        (return-from scan-braced-var-ref (make-var-ref-part :name name)))
      (when (lex-eof-p lx)
        (lex-incomplete lx :unclosed-subst "Unclosed ${...} parameter expansion" sp sl sc))
      ;; Parse operator
      (let* ((c0 (lex-peek lx 0))
             (c1 (lex-peek lx 1))
             (op nil))
        (cond
          ((and (eql c0 #\:) (eql c1 #\-)) (lex-advance lx) (lex-advance lx) (setf op :default-nonempty))
          ((eql c0 #\-)                    (lex-advance lx) (setf op :default))
          ((and (eql c0 #\:) (eql c1 #\=)) (lex-advance lx) (lex-advance lx) (setf op :assign-nonempty))
          ((eql c0 #\=)                    (lex-advance lx) (setf op :assign))
          ((and (eql c0 #\:) (eql c1 #\?)) (lex-advance lx) (lex-advance lx) (setf op :error-nonempty))
          ((eql c0 #\?)                    (lex-advance lx) (setf op :error))
          ((and (eql c0 #\:) (eql c1 #\+)) (lex-advance lx) (lex-advance lx) (setf op :alt-nonempty))
          ((eql c0 #\+)                    (lex-advance lx) (setf op :alt))
          ((and (eql c0 #\#) (eql c1 #\#)) (lex-advance lx) (lex-advance lx) (setf op :strip-prefix-greedy))
          ((eql c0 #\#)                    (lex-advance lx) (setf op :strip-prefix))
          ((and (eql c0 #\%) (eql c1 #\%)) (lex-advance lx) (lex-advance lx) (setf op :strip-suffix-greedy))
          ((eql c0 #\%)                    (lex-advance lx) (setf op :strip-suffix))
          (t (lex-error lx (format nil "Unsupported parameter expansion operator '~C' in ${~A...}" c0 name)
                        sp sl sc)))
        ;; Scan argument word until matching '}'
        (let ((arg-parts nil)
              (buf (make-string-output-stream)))
          (flet ((flush-lit ()
                   (let ((s (get-output-stream-string buf)))
                     (when (> (length s) 0)
                       (push (make-literal-part :text s) arg-parts)))))
            (loop
              (when (lex-eof-p lx)
                (lex-incomplete lx :unclosed-subst "Unclosed ${...} parameter expansion" sp sl sc))
              (let ((c (lex-peek lx)))
                (cond
                  ((char= c #\})
                   (lex-advance lx)
                   (flush-lit)
                   (return (make-var-ref-part :name name :op op
                                              :arg (make-word-node :parts (nreverse arg-parts)))))
                  ((char= c #\\)
                   (lex-advance lx)
                   (unless (lex-eof-p lx) (write-char (lex-advance lx) buf)))
                  ((char= c #\')
                   (flush-lit)
                   (push (scan-single-quoted lx) arg-parts))
                  ((char= c #\")
                   (flush-lit)
                   (push (scan-double-quoted lx) arg-parts))
                  ((char= c #\$)
                   (flush-lit)
                   (push (scan-dollar lx) arg-parts))
                  ((lisp-trigger-kind lx)
                   (flush-lit)
                   (push (scan-lisp-part lx (lisp-trigger-kind lx)) arg-parts))
                  (t (write-char (lex-advance lx) buf)))))))))))

(defun scan-arith-source (lx)
  "Starting at '((' inside '$((...))', scan until matching '))' and return inner expression string."
  (let ((sp (lexer-pos lx)) (sl (lexer-line lx)) (sc (lexer-column lx))
        (paren-depth 0))
    (lex-advance lx) ; first '('
    (lex-advance lx) ; second '('
    (let ((start (lexer-pos lx)))
      (loop
        (when (lex-eof-p lx)
          (lex-incomplete lx :unclosed-subst "Unclosed $((...)) arithmetic expansion" sp sl sc))
        (let ((c (lex-peek lx)))
          (cond
            ((and (char= c #\)) (zerop paren-depth) (eql (lex-peek lx 1) #\)))
             (let ((inner (subseq (lexer-input lx) start (lexer-pos lx))))
               (lex-advance lx)
               (lex-advance lx)
               (return inner)))
            ((char= c #\() (incf paren-depth) (lex-advance lx))
            ((char= c #\)) (when (> paren-depth 0) (decf paren-depth)) (lex-advance lx))
            (t (lex-advance lx))))))))

(defun scan-dollar (lx)
  "Scan a $ construct: $'...', ${...}, $((...)), $(...), $var, or literal '$'."
  (let ((next (lex-peek lx 1)))
    (cond
      ((eql next #\')
       (scan-ansi-c-quoted lx))
      ((eql next #\{)
       (lex-advance lx) ; $
       (lex-advance lx) ; {
       (scan-braced-var-ref lx))
      ((and (eql next #\() (eql (lex-peek lx 2) #\())
       (lex-advance lx) ; $
       (make-arith-part :source (scan-arith-source lx)))
      ((eql next #\()
       (lex-advance lx) ; $
       (let ((inner (scan-cmd-subst-source lx)))
         (make-cmd-subst-part :ast (parse-input inner))))
      ((special-var-char-p next)
       (lex-advance lx)
       (make-var-ref-part :name (string (lex-advance lx))))
      ((var-name-start-p next)
       (lex-advance lx)
       (let ((st (lexer-pos lx)))
         (loop while (var-name-char-p (lex-peek lx)) do (lex-advance lx))
         (make-var-ref-part :name (subseq (lexer-input lx) st (lexer-pos lx)))))
      (t
       (lex-advance lx)
       (make-literal-part :text "$")))))

(defun scan-double-quoted (lx)
  (let ((sp (lexer-pos lx)) (sl (lexer-line lx)) (sc (lexer-column lx))
        (parts nil)
        (buf (make-string-output-stream)))
    (lex-advance lx) ; opening "
    (flet ((flush-lit ()
             (let ((s (get-output-stream-string buf)))
               (when (> (length s) 0)
                 (push (make-literal-part :text s) parts)))))
      (loop
        (when (lex-eof-p lx)
          (lex-incomplete lx :unclosed-quote "Unclosed double quote" sp sl sc))
        (let ((c (lex-peek lx)))
          (cond
            ((char= c #\")
             (lex-advance lx)
             (flush-lit)
             (return (make-double-quoted-part :parts (nreverse parts))))
            ((char= c #\\)
             (lex-advance lx)
             (when (lex-eof-p lx)
               (lex-incomplete lx :unclosed-quote "Unclosed escape in double quote" sp sl sc))
             (let ((e (lex-advance lx)))
               (cond
                 ((char= e #\Newline) nil) ; line continuation
                 ((member e '(#\" #\$ #\\ #\`)) (write-char e buf))
                 (t (write-char #\\ buf) (write-char e buf)))))
            ((char= c #\$)
             (flush-lit)
             (push (scan-dollar lx) parts))
            ((lisp-trigger-kind lx)
             (flush-lit)
             (push (scan-lisp-part lx (lisp-trigger-kind lx)) parts))
            (t (write-char (lex-advance lx) buf))))))))

;;; Heredoc resolution on newline

(defun strip-leading-tabs (line)
  (let ((i 0) (len (length line)))
    (loop while (and (< i len) (char= (char line i) #\Tab)) do (incf i))
    (subseq line i)))

(defun consume-pending-heredocs (lx)
  "Consume heredoc bodies queued on the line that just ended with a newline."
  (let ((pending (nreverse (lexer-pending-heredocs lx))))
    (setf (lexer-pending-heredocs lx) nil)
    (dolist (entry pending)
      (destructuring-bind (tok delim strip-tabs-p quoted-p) entry
        (declare (ignore quoted-p))
        (let ((sp (token-position tok)) (sl (token-line tok)) (sc (token-column tok))
              (out (make-string-output-stream))
              (found nil))
          (loop while (not (lex-eof-p lx))
                do (let ((line-start (lexer-pos lx)))
                     (loop while (and (not (lex-eof-p lx))
                                      (char/= (lex-peek lx) #\Newline))
                           do (lex-advance lx))
                     (let* ((raw-line (subseq (lexer-input lx) line-start (lexer-pos lx)))
                            (line (if strip-tabs-p (strip-leading-tabs raw-line) raw-line)))
                       (when (eql (lex-peek lx) #\Newline)
                         (lex-advance lx))
                       (when (string= line delim)
                         (setf found t)
                         (return))
                       (write-string line out)
                       (write-char #\Newline out))))
          (unless found
            (lex-incomplete lx :unclosed-heredoc
                            (format nil "Unterminated heredoc (expected '~A')" delim)
                            sp sl sc))
          (setf (token-value tok) (get-output-stream-string out)))))))

;;; Main word & operator scanner

(defun word-delimiter-p (c)
  (or (null c)
      (member c '(#\Space #\Tab #\Return #\Newline #\| #\& #\; #\( #\) #\< #\>))))

(defun scan-word (lx)
  "Scan a shell word (possibly composed of multiple literal/quoted/expansion/lisp parts)."
  (let ((sp (lexer-pos lx)) (sl (lexer-line lx)) (sc (lexer-column lx))
        (parts nil)
        (buf (make-string-output-stream)))
    (flet ((flush-lit ()
             (let ((s (get-output-stream-string buf)))
               (when (> (length s) 0)
                 (push (make-literal-part :text s) parts)))))
      (loop
        (let ((c (lex-peek lx)))
          (when (word-delimiter-p c)
            (return))
          (cond
            ((char= c #\\)
             (lex-advance lx)
             (cond
               ((lex-eof-p lx) (write-char #\\ buf))
               ((char= (lex-peek lx) #\Newline) (lex-advance lx)) ; line continuation
               (t
                (flush-lit)
                ;; Preserve backslash-escaped char as single-quoted so globbing won't touch it
                (push (make-single-quoted-part :text (string (lex-advance lx))) parts))))
            ((char= c #\')
             (flush-lit)
             (push (scan-single-quoted lx) parts))
            ((char= c #\")
             (flush-lit)
             (push (scan-double-quoted lx) parts))
            ((char= c #\$)
             (flush-lit)
             (push (scan-dollar lx) parts))
            ((lisp-trigger-kind lx)
             (flush-lit)
             (push (scan-lisp-part lx (lisp-trigger-kind lx)) parts))
            (t (write-char (lex-advance lx) buf)))))
      (flush-lit))
    (let* ((final-parts (nreverse parts))
           (next-c (lex-peek lx)))
      ;; Detect IO_NUMBER (pure digits immediately followed by < or >)
      (if (and (= (length final-parts) 1)
               (literal-part-p (first final-parts))
               (every #'digit-char-p (part-text (first final-parts)))
               (and next-c (or (char= next-c #\<) (char= next-c #\>))))
          (make-token :type :io-number
                      :value (parse-integer (part-text (first final-parts)))
                      :position sp :line sl :column sc)
          (make-token :type :word
                      :value (make-word-node :parts final-parts)
                      :position sp :line sl :column sc)))))

(defun word-node->heredoc-delim (word)
  "Extract (values delim-string quoted-p) from heredoc delimiter WORD-NODE."
  (let ((quoted-p nil)
        (out (make-string-output-stream)))
    (dolist (p (word-parts word))
      (cond
        ((literal-part-p p) (write-string (part-text p) out))
        ((single-quoted-part-p p) (setf quoted-p t) (write-string (part-text p) out))
        ((ansi-c-quoted-part-p p) (setf quoted-p t) (write-string (part-text p) out))
        ((double-quoted-part-p p)
         (setf quoted-p t)
         (dolist (dp (part-parts p))
           (when (literal-part-p dp) (write-string (part-text dp) out))))))
    (values (get-output-stream-string out) quoted-p)))

(defun tokenize (input)
  "Tokenize INPUT string into a list of TOKEN structs terminated by an :EOF token."
  (let ((lx (make-lexer :input input :len (length input)))
        (tokens nil)
        (expect-heredoc-delim nil)) ; (tok strip-tabs-p)
    (loop
      ;; Skip horizontal whitespace
      (loop while (and (not (lex-eof-p lx))
                       (member (lex-peek lx) '(#\Space #\Tab #\Return)))
            do (lex-advance lx))
      ;; Handle line continuation \<newline> outside words
      (loop while (and (eql (lex-peek lx) #\\) (eql (lex-peek lx 1) #\Newline))
            do (lex-advance lx)
               (lex-advance lx)
               (loop while (and (not (lex-eof-p lx))
                                (member (lex-peek lx) '(#\Space #\Tab #\Return)))
                     do (lex-advance lx)))
      ;; Skip comments starting with # at token boundary
      (when (eql (lex-peek lx) #\#)
        (loop while (and (not (lex-eof-p lx)) (char/= (lex-peek lx) #\Newline))
              do (lex-advance lx)))
      (when (lex-eof-p lx)
        (when (lexer-pending-heredocs lx)
          (consume-pending-heredocs lx))
        (push (make-token :type :eof :position (lexer-pos lx)
                          :line (lexer-line lx) :column (lexer-column lx))
              tokens)
        (return (nreverse tokens)))
      (let* ((sp (lexer-pos lx)) (sl (lexer-line lx)) (sc (lexer-column lx))
             (c0 (lex-peek lx 0))
             (c1 (lex-peek lx 1))
             (c2 (lex-peek lx 2))
             (tok nil))
        (cond
          ((char= c0 #\Newline)
           (lex-advance lx)
           (setf tok (make-token :type :newline :value "\n" :position sp :line sl :column sc))
           (when (lexer-pending-heredocs lx)
             (consume-pending-heredocs lx)))
          ((char= c0 #\|)
           (lex-advance lx)
           (if (eql c1 #\|)
               (progn (lex-advance lx)
                      (setf tok (make-token :type :or-if :value "||" :position sp :line sl :column sc)))
               (setf tok (make-token :type :pipe :value "|" :position sp :line sl :column sc))))
          ((char= c0 #\&)
           (lex-advance lx)
           (cond
             ((eql c1 #\&)
              (lex-advance lx)
              (setf tok (make-token :type :and-if :value "&&" :position sp :line sl :column sc)))
             ((and (eql c1 #\>) (eql c2 #\>))
              (lex-advance lx) (lex-advance lx)
              (setf tok (make-token :type :redir-append-err :value "&>>" :position sp :line sl :column sc)))
             ((eql c1 #\>)
              (lex-advance lx)
              (setf tok (make-token :type :redir-out-err :value "&>" :position sp :line sl :column sc)))
             (t
              (setf tok (make-token :type :amp :value "&" :position sp :line sl :column sc)))))
          ((char= c0 #\;)
           (lex-advance lx)
           (if (eql c1 #\;)
               (progn (lex-advance lx)
                      (setf tok (make-token :type :dsemi :value ";;" :position sp :line sl :column sc)))
               (setf tok (make-token :type :semi :value ";" :position sp :line sl :column sc))))
          ((char= c0 #\()
           (lex-advance lx)
           (setf tok (make-token :type :lparen :value "(" :position sp :line sl :column sc)))
          ((char= c0 #\))
           (lex-advance lx)
           (setf tok (make-token :type :rparen :value ")" :position sp :line sl :column sc)))
          ((char= c0 #\<)
           (cond
             ((eql c1 #\()
              (lex-advance lx) ; <
              (let ((inner (scan-cmd-subst-source lx)))
                (setf tok (make-token :type :word
                                      :value (make-word-node
                                              :parts (list (make-proc-subst-part
                                                            :dir :in
                                                            :ast (parse-input inner))))
                                      :position sp :line sl :column sc))))
             (t
              (lex-advance lx)
              (cond
                ((and (eql c1 #\<) (eql c2 #\<))
                 (lex-advance lx) (lex-advance lx)
                 (setf tok (make-token :type :herestring :value "<<<" :position sp :line sl :column sc)))
                ((and (eql c1 #\<) (eql c2 #\-))
                 (lex-advance lx) (lex-advance lx)
                 (setf tok (make-token :type :heredoc-strip :value "<<-" :position sp :line sl :column sc)))
                ((eql c1 #\<)
                 (lex-advance lx)
                 (setf tok (make-token :type :heredoc :value "<<" :position sp :line sl :column sc)))
                ((eql c1 #\&)
                 (lex-advance lx)
                 (setf tok (make-token :type :redir-dup-in :value "<&" :position sp :line sl :column sc)))
                ((eql c1 #\>)
                 (lex-advance lx)
                 (setf tok (make-token :type :redir-inout :value "<>" :position sp :line sl :column sc)))
                (t
                 (setf tok (make-token :type :redir-in :value "<" :position sp :line sl :column sc)))))))
          ((char= c0 #\>)
           (cond
             ((eql c1 #\()
              (lex-advance lx) ; >
              (let ((inner (scan-cmd-subst-source lx)))
                (setf tok (make-token :type :word
                                      :value (make-word-node
                                              :parts (list (make-proc-subst-part
                                                            :dir :out
                                                            :ast (parse-input inner))))
                                      :position sp :line sl :column sc))))
             (t
              (lex-advance lx)
              (cond
                ((eql c1 #\>)
                 (lex-advance lx)
                 (setf tok (make-token :type :redir-append :value ">>" :position sp :line sl :column sc)))
                ((eql c1 #\&)
                 (lex-advance lx)
                 (setf tok (make-token :type :redir-dup-out :value ">&" :position sp :line sl :column sc)))
                ((eql c1 #\|)
                 (lex-advance lx)
                 (setf tok (make-token :type :redir-clobber :value ">|" :position sp :line sl :column sc)))
                (t
                 (setf tok (make-token :type :redir-out :value ">" :position sp :line sl :column sc)))))))
          (t
           (setf tok (scan-word lx))))
        ;; Wire heredoc delimiter immediately after << or <<-
        (cond
          (expect-heredoc-delim
           (unless (eq (token-type tok) :word)
             (lex-error lx "Expected heredoc delimiter word" sp sl sc))
           (destructuring-bind (hd-tok strip-tabs-p) expect-heredoc-delim
             (declare (ignore hd-tok))
             (multiple-value-bind (delim quoted-p) (word-node->heredoc-delim (token-value tok))
               (setf (token-type tok) (if quoted-p :heredoc-body-quoted :heredoc-body))
               (push (list tok delim strip-tabs-p quoted-p) (lexer-pending-heredocs lx))))
           (setf expect-heredoc-delim nil)
           (push tok tokens))
          ((member (token-type tok) '(:heredoc :heredoc-strip))
           (setf expect-heredoc-delim (list tok (eq (token-type tok) :heredoc-strip)))
           (push tok tokens))
          (t
           (push tok tokens)))))))
