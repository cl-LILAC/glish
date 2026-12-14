;;;; parser.lisp — Recursive-descent POSIX/Bash 80/20 + Quasiquote Lisp parser

(in-package #:glish.parser)

(defstruct parser
  (tokens #() :type simple-vector)
  (index  0   :type fixnum))

(defun p-peek (p &optional (offset 0))
  (let ((idx (+ (parser-index p) offset)))
    (if (< idx (length (parser-tokens p)))
        (aref (parser-tokens p) idx)
        (aref (parser-tokens p) (1- (length (parser-tokens p)))))))

(defun p-advance (p)
  (prog1 (p-peek p)
    (when (< (parser-index p) (1- (length (parser-tokens p))))
      (incf (parser-index p)))))

(defun p-error (p message &optional (tok (p-peek p)))
  (error 'glish-parse-error
         :message message
         :position (token-position tok)
         :line (token-line tok)
         :column (token-column tok)))

(defun p-incomplete (p reason message &optional (tok (p-peek p)))
  (error 'incomplete-input-error
         :reason reason
         :message message
         :position (token-position tok)
         :line (token-line tok)
         :column (token-column tok)))

(defun skip-newlines (p)
  (loop while (eq (token-type (p-peek p)) :newline)
        do (p-advance p)))

(defun word-literal-string (word)
  "If WORD-NODE is a single unquoted LITERAL-PART, return its string; else NIL."
  (when (word-node-p word)
    (let ((parts (word-parts word)))
      (when (and (= (length parts) 1) (literal-part-p (first parts)))
        (part-text (first parts))))))

(defun word-standalone-lisp-source (word)
  "If WORD-NODE is a single LISP-EVAL-PART (from ,(...) or λ(...)), return its source string."
  (when (word-node-p word)
    (let ((parts (word-parts word)))
      (when (and (= (length parts) 1) (lisp-eval-part-p (first parts)))
        (lisp-source (first parts))))))

(defun tok-keyword-p (tok kw)
  (and (eq (token-type tok) :word)
       (let ((lit (word-literal-string (token-value tok))))
         (and lit (string= lit kw)))))

(defun split-assignment-word (word)
  "If WORD-NODE begins with NAME=..., return (values name value-word-node); else NIL."
  (let ((parts (word-parts word)))
    (when (and parts (literal-part-p (first parts)))
      (let* ((txt (part-text (first parts)))
             (eq-pos (position #\= txt)))
        (when (and eq-pos (> eq-pos 0))
          (let ((name (subseq txt 0 eq-pos)))
            (when (and (var-name-start-p (char name 0))
                       (every #'var-name-char-p name))
              (let* ((rest-txt (subseq txt (1+ eq-pos)))
                     (val-parts (if (> (length rest-txt) 0)
                                    (cons (make-literal-part :text rest-txt) (rest parts))
                                    (rest parts))))
                (values name (make-word-node :parts val-parts))))))))))

;;; Redirection parsing

(defun redir-token-op (tt)
  (case tt
    (:redir-in         :in)
    (:redir-out        :out)
    (:redir-append     :append)
    (:redir-clobber    :clobber)
    (:redir-inout      :inout)
    (:redir-dup-in     :dup-in)
    (:redir-dup-out    :dup-out)
    (:redir-out-err    :out-err)
    (:redir-append-err :append-err)
    (:herestring       :herestring)
    (:heredoc          :heredoc)
    (:heredoc-strip    :heredoc)
    (otherwise         nil)))

(defun at-redirection-p (p)
  (or (eq (token-type (p-peek p)) :io-number)
      (not (null (redir-token-op (token-type (p-peek p)))))))

(defun parse-redirection (p)
  (let ((fd nil))
    (when (eq (token-type (p-peek p)) :io-number)
      (setf fd (token-value (p-advance p))))
    (let* ((op-tok (p-advance p))
           (op (redir-token-op (token-type op-tok))))
      (unless op
        (p-error p "Expected redirection operator" op-tok))
      (let ((tgt (p-peek p)))
        (cond
          ((member (token-type tgt) '(:heredoc-body :heredoc-body-quoted))
           (p-advance p)
           (make-redirect-node
            :fd fd
            :op (if (eq (token-type tgt) :heredoc-body-quoted) :heredoc-quoted :heredoc)
            :target (token-value tgt)))
          ((eq (token-type tgt) :word)
           (p-advance p)
           (make-redirect-node :fd fd :op op :target (token-value tgt)))
          ((eq (token-type tgt) :eof)
           (p-incomplete p :trailing-redirect "Expected redirection target" tgt))
          (t
           (p-error p "Expected redirection target word" tgt)))))))

(defun parse-trailing-redirects (p)
  (let ((redirs nil))
    (loop while (at-redirection-p p)
          do (push (parse-redirection p) redirs))
    (nreverse redirs)))

;;; Stop-token predicates for compound command bodies

(defun at-stop-keyword-p (p stop-keywords)
  (let ((tok (p-peek p)))
    (and (eq (token-type tok) :word)
         (let ((lit (word-literal-string (token-value tok))))
           (and lit (member lit stop-keywords :test #'string=))))))

(defun at-list-terminator-p (p stop-keywords)
  (let ((tt (token-type (p-peek p))))
    (or (member tt '(:eof :rparen :dsemi))
        (at-stop-keyword-p p stop-keywords))))

;;; Grammar rules

(defun parse-compound-list (p &optional stop-keywords)
  "Parse a sequence of pipelines/and-ors separated by ;, &, or newlines."
  (skip-newlines p)
  (let ((items nil))
    (loop while (not (at-list-terminator-p p stop-keywords))
          do (let ((stmt (parse-and-or p))
                   (mode :sync))
               (let ((tt (token-type (p-peek p))))
                 (cond
                   ((eq tt :amp)
                    (p-advance p)
                    (setf mode :async))
                   ((member tt '(:semi :newline))
                    (p-advance p))))
               (push (cons stmt mode) items)
               (skip-newlines p)))
    (let ((ordered (nreverse items)))
      (cond
        ((null ordered) nil)
        ((and (= (length ordered) 1) (eq (cdar ordered) :sync))
         (caar ordered))
        (t (make-list-node :items ordered))))))

(defun parse-and-or (p)
  (let ((left (parse-pipeline p)))
    (loop while (member (token-type (p-peek p)) '(:and-if :or-if))
          do (let* ((op-tok (p-advance p))
                    (op (if (eq (token-type op-tok) :and-if) :and :or)))
               (skip-newlines p)
               (when (eq (token-type (p-peek p)) :eof)
                 (p-incomplete p :trailing-operator
                               (format nil "Expected command after ~A" (token-value op-tok))
                               op-tok))
               (let ((right (parse-pipeline p)))
                 (setf left (make-and-or-node :op op :left left :right right)))))
    left))

(defun parse-pipeline (p)
  (let ((negated-p nil))
    (when (tok-keyword-p (p-peek p) "!")
      (p-advance p)
      (setf negated-p t))
    (let ((stages (list (parse-command p))))
      (loop while (eq (token-type (p-peek p)) :pipe)
            do (let ((pipe-tok (p-advance p)))
                 (skip-newlines p)
                 (when (eq (token-type (p-peek p)) :eof)
                   (p-incomplete p :trailing-pipe "Expected command after '|'" pipe-tok))
                 (push (parse-command p) stages)))
      (let ((ordered (nreverse stages)))
        (if (and (= (length ordered) 1) (not negated-p))
            (first ordered)
            (make-pipeline-node :commands ordered :negated-p negated-p))))))

(defun parse-command (p)
  (let ((tok (p-peek p)))
    (cond
      ((eq (token-type tok) :lparen)    (parse-subshell p))
      ((tok-keyword-p tok "{")          (parse-brace-group p))
      ((tok-keyword-p tok "if")         (parse-if p))
      ((tok-keyword-p tok "for")        (parse-for p))
      ((tok-keyword-p tok "while")      (parse-while p nil))
      ((tok-keyword-p tok "until")      (parse-while p t))
      ((tok-keyword-p tok "case")       (parse-case p))
      ((tok-keyword-p tok "[[")         (parse-ext-test p))
      ((tok-keyword-p tok "function")   (parse-function-keyword p))
      ;; POSIX function definition: name () body
      ((and (eq (token-type tok) :word)
            (word-literal-string (token-value tok))
            (eq (token-type (p-peek p 1)) :lparen)
            (eq (token-type (p-peek p 2)) :rparen))
       (parse-function-posix p))
      ;; Standalone top-level Lisp statement: ,(...) or λ(...) [redirects...]
      ((and (eq (token-type tok) :word)
            (word-standalone-lisp-source (token-value tok)))
       (let ((src (word-standalone-lisp-source (token-value (p-advance p)))))
         (make-lisp-statement-node :source src :redirects (parse-trailing-redirects p))))
      (t
       (parse-simple-command p)))))

(defun parse-subshell (p)
  (let ((open-tok (p-advance p))) ; '('
    (let ((body (parse-compound-list p nil)))
      (unless (eq (token-type (p-peek p)) :rparen)
        (if (eq (token-type (p-peek p)) :eof)
            (p-incomplete p :unclosed-paren "Unclosed '(' subshell" open-tok)
            (p-error p "Expected ')' to close subshell")))
      (p-advance p)
      (make-subshell-node :body body :redirects (parse-trailing-redirects p)))))

(defun parse-brace-group (p)
  (let ((open-tok (p-advance p))) ; '{'
    (let ((body (parse-compound-list p '("}"))))
      (unless (tok-keyword-p (p-peek p) "}")
        (if (eq (token-type (p-peek p)) :eof)
            (p-incomplete p :unclosed-block "Unclosed '{' group" open-tok)
            (p-error p "Expected '}' to close brace group")))
      (p-advance p)
      (make-brace-group-node :body body :redirects (parse-trailing-redirects p)))))

(defun expect-keyword (p kw reason open-tok)
  (skip-newlines p)
  (cond
    ((tok-keyword-p (p-peek p) kw) (p-advance p))
    ((eq (token-type (p-peek p)) :eof)
     (p-incomplete p reason (format nil "Expected '~A'" kw) open-tok))
    (t (p-error p (format nil "Expected '~A'" kw)))))

(defun parse-if (p)
  (let ((open-tok (p-advance p)) ; 'if'
        (clauses nil)
        (else-body nil))
    (loop
      (let ((cond-ast (parse-compound-list p '("then"))))
        (expect-keyword p "then" :unclosed-block open-tok)
        (let ((then-ast (parse-compound-list p '("elif" "else" "fi"))))
          (push (cons cond-ast then-ast) clauses)))
      (cond
        ((tok-keyword-p (p-peek p) "elif")
         (p-advance p))
        ((tok-keyword-p (p-peek p) "else")
         (p-advance p)
         (setf else-body (parse-compound-list p '("fi")))
         (return))
        (t (return))))
    (expect-keyword p "fi" :unclosed-block open-tok)
    (make-if-node :clauses (nreverse clauses)
                  :else else-body
                  :redirects (parse-trailing-redirects p))))

(defun parse-for (p)
  (let ((open-tok (p-advance p))) ; 'for'
    (let ((var-tok (p-peek p)))
      (unless (and (eq (token-type var-tok) :word) (word-literal-string (token-value var-tok)))
        (p-error p "Expected loop variable name after 'for'" var-tok))
      (let ((var (word-literal-string (token-value (p-advance p))))
            (words :positional))
        (skip-newlines p)
        (when (tok-keyword-p (p-peek p) "in")
          (p-advance p)
          (let ((wlist nil))
            (loop while (and (eq (token-type (p-peek p)) :word)
                             (not (tok-keyword-p (p-peek p) "do")))
                  do (push (token-value (p-advance p)) wlist))
            (setf words (nreverse wlist))))
        (when (member (token-type (p-peek p)) '(:semi :newline))
          (p-advance p))
        (expect-keyword p "do" :unclosed-block open-tok)
        (let ((body (parse-compound-list p '("done"))))
          (expect-keyword p "done" :unclosed-block open-tok)
          (make-for-node :var var :words words :body body
                         :redirects (parse-trailing-redirects p)))))))

(defun parse-while (p until-p)
  (let ((open-tok (p-advance p))) ; 'while' or 'until'
    (let ((cond-ast (parse-compound-list p '("do"))))
      (expect-keyword p "do" :unclosed-block open-tok)
      (let ((body (parse-compound-list p '("done"))))
        (expect-keyword p "done" :unclosed-block open-tok)
        (make-while-node :cond cond-ast :body body :until-p until-p
                         :redirects (parse-trailing-redirects p))))))

(defun parse-case (p)
  (let ((open-tok (p-advance p))) ; 'case'
    (unless (eq (token-type (p-peek p)) :word)
      (p-error p "Expected word after 'case'"))
    (let ((subject (token-value (p-advance p)))
          (items nil))
      (expect-keyword p "in" :unclosed-block open-tok)
      (skip-newlines p)
      (loop while (not (tok-keyword-p (p-peek p) "esac"))
            do (when (eq (token-type (p-peek p)) :eof)
                 (p-incomplete p :unclosed-block "Unclosed 'case' statement" open-tok))
               ;; Optional leading '('
               (when (eq (token-type (p-peek p)) :lparen)
                 (p-advance p))
               (let ((patterns nil))
                 (loop
                   (unless (eq (token-type (p-peek p)) :word)
                     (p-error p "Expected case pattern word"))
                   (push (token-value (p-advance p)) patterns)
                   (if (eq (token-type (p-peek p)) :pipe)
                       (p-advance p)
                       (return)))
                 (unless (eq (token-type (p-peek p)) :rparen)
                   (p-error p "Expected ')' after case pattern"))
                 (p-advance p)
                 (let ((body (parse-compound-list p '("esac"))))
                   (when (eq (token-type (p-peek p)) :dsemi)
                     (p-advance p))
                   (skip-newlines p)
                   (push (cons (nreverse patterns) body) items))))
      (expect-keyword p "esac" :unclosed-block open-tok)
      (make-case-node :word subject :items (nreverse items)
                      :redirects (parse-trailing-redirects p)))))

(defun parse-ext-test (p)
  "Parse Bash [[ ... ]] extended conditional expression."
  (let ((open-tok (p-advance p)) ; '[['
        (items nil))
    (loop
      (let ((tok (p-peek p)))
        (cond
          ((tok-keyword-p tok "]]")
           (p-advance p)
           (return (make-ext-test-node :tokens (nreverse items)
                                       :redirects (parse-trailing-redirects p))))
          ((eq (token-type tok) :eof)
           (p-incomplete p :unclosed-block "Unclosed '[[' conditional expression" open-tok))
          ((eq (token-type tok) :newline)
           (p-advance p))
          ((member (token-type tok) '(:and-if :or-if :lparen :rparen :redir-in :redir-out))
           (push (cons :op (token-value (p-advance p))) items))
          ((eq (token-type tok) :word)
           (push (cons :word (token-value (p-advance p))) items))
          (t
           (p-error p (format nil "Unexpected token ~S inside [[ ... ]]" (token-value tok)) tok)))))))

(defun parse-function-posix (p)
  (let ((name (word-literal-string (token-value (p-advance p)))))
    (p-advance p) ; (
    (p-advance p) ; )
    (skip-newlines p)
    (let ((body (parse-command p)))
      (make-function-def-node :name name :body body :redirects (parse-trailing-redirects p)))))

(defun parse-function-keyword (p)
  (p-advance p) ; 'function'
  (unless (and (eq (token-type (p-peek p)) :word)
               (word-literal-string (token-value (p-peek p))))
    (p-error p "Expected function name after 'function'"))
  (let ((name (word-literal-string (token-value (p-advance p)))))
    (when (and (eq (token-type (p-peek p)) :lparen)
               (eq (token-type (p-peek p 1)) :rparen))
      (p-advance p)
      (p-advance p))
    (skip-newlines p)
    (let ((body (parse-command p)))
      (make-function-def-node :name name :body body :redirects (parse-trailing-redirects p)))))

(defun parse-simple-command (p)
  (let ((assignments nil)
        (words nil)
        (redirects nil))
    (loop
      (cond
        ((at-redirection-p p)
         (push (parse-redirection p) redirects))
        ((eq (token-type (p-peek p)) :word)
         (let ((w (token-value (p-advance p))))
           (if (null words)
               (multiple-value-bind (aname aval) (split-assignment-word w)
                 (if aname
                     (push (make-assignment-node :name aname :value aval) assignments)
                     (push w words)))
               (push w words))))
        (t (return))))
    (when (and (null assignments) (null words) (null redirects))
      (p-error p (format nil "Unexpected token ~S" (token-value (p-peek p)))))
    (make-simple-command-node :assignments (nreverse assignments)
                              :words (nreverse words)
                              :redirects (nreverse redirects))))

(defun parse-input (input)
  "Parse shell + quasiquote Lisp INPUT string into an AST node (or NIL if blank/comment-only)."
  (let* ((toks (tokenize input))
         (p (make-parser :tokens (coerce toks 'simple-vector))))
    (let ((ast (parse-compound-list p nil)))
      (unless (eq (token-type (p-peek p)) :eof)
        (p-error p (format nil "Unexpected trailing token ~S" (token-value (p-peek p)))))
      ast)))
