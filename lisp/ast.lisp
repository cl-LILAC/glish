;;;; ast.lisp — AST classes, constructors, predicates, and parse conditions for glish

(in-package #:glish.ast)

;;; Conditions

(define-condition glish-parse-error (error)
  ((message  :initarg :message  :initform "Parse error" :reader parse-error-message)
   (position :initarg :position :initform 0             :reader parse-error-position)
   (line     :initarg :line     :initform 1             :reader parse-error-line)
   (column   :initarg :column   :initform 1             :reader parse-error-column))
  (:report (lambda (c stream)
             (format stream "Parse error at line ~D, col ~D: ~A"
                     (parse-error-line c)
                     (parse-error-column c)
                     (parse-error-message c)))))

(define-condition incomplete-input-error (glish-parse-error)
  ((reason :initarg :reason :initform :unexpected-eof :reader incomplete-input-reason))
  (:report (lambda (c stream)
             (format stream "Incomplete input (~A) at line ~D, col ~D: ~A"
                     (incomplete-input-reason c)
                     (parse-error-line c)
                     (parse-error-column c)
                     (parse-error-message c)))))

;;; Word & Word Parts

(defclass word-node ()
  ((parts :initarg :parts :initform nil :accessor word-parts)))
(defun make-word-node (&key parts) (make-instance 'word-node :parts parts))
(defun word-node-p (x) (typep x 'word-node))

(defclass literal-part ()
  ((text :initarg :text :initform "" :accessor part-text)))
(defun make-literal-part (&key (text "")) (make-instance 'literal-part :text text))
(defun literal-part-p (x) (typep x 'literal-part))

(defclass single-quoted-part ()
  ((text :initarg :text :initform "" :accessor part-text)))
(defun make-single-quoted-part (&key (text "")) (make-instance 'single-quoted-part :text text))
(defun single-quoted-part-p (x) (typep x 'single-quoted-part))

(defclass double-quoted-part ()
  ((parts :initarg :parts :initform nil :accessor part-parts)))
(defun make-double-quoted-part (&key parts) (make-instance 'double-quoted-part :parts parts))
(defun double-quoted-part-p (x) (typep x 'double-quoted-part))

(defclass ansi-c-quoted-part ()
  ((text :initarg :text :initform "" :accessor part-text)))
(defun make-ansi-c-quoted-part (&key (text "")) (make-instance 'ansi-c-quoted-part :text text))
(defun ansi-c-quoted-part-p (x) (typep x 'ansi-c-quoted-part))

(defclass var-ref-part ()
  ((name :initarg :name :initform ""  :accessor var-name)
   (op   :initarg :op   :initform nil :accessor var-op)
   (arg  :initarg :arg  :initform nil :accessor var-arg)))
(defun make-var-ref-part (&key (name "") op arg)
  (make-instance 'var-ref-part :name name :op op :arg arg))
(defun var-ref-part-p (x) (typep x 'var-ref-part))

(defclass cmd-subst-part ()
  ((ast :initarg :ast :initform nil :accessor cmd-subst-ast)))
(defun make-cmd-subst-part (&key ast) (make-instance 'cmd-subst-part :ast ast))
(defun cmd-subst-part-p (x) (typep x 'cmd-subst-part))

(defclass lisp-eval-part ()
  ((source :initarg :source :initform "" :accessor lisp-source)))
(defun make-lisp-eval-part (&key (source "")) (make-instance 'lisp-eval-part :source source))
(defun lisp-eval-part-p (x) (typep x 'lisp-eval-part))

(defclass lisp-splice-part ()
  ((source :initarg :source :initform "" :accessor lisp-source)))
(defun make-lisp-splice-part (&key (source "")) (make-instance 'lisp-splice-part :source source))
(defun lisp-splice-part-p (x) (typep x 'lisp-splice-part))

(defclass arith-part ()
  ((source :initarg :source :initform "" :accessor arith-source)))
(defun make-arith-part (&key (source "")) (make-instance 'arith-part :source source))
(defun arith-part-p (x) (typep x 'arith-part))

(defclass proc-subst-part ()
  ((dir :initarg :dir :initform :in  :accessor proc-subst-dir) ; :in for <(...), :out for >(...)
   (ast :initarg :ast :initform nil  :accessor proc-subst-ast)))
(defun make-proc-subst-part (&key (dir :in) ast)
  (make-instance 'proc-subst-part :dir dir :ast ast))
(defun proc-subst-part-p (x) (typep x 'proc-subst-part))

;;; Redirections & Assignments

(defclass redirect-node ()
  ((fd     :initarg :fd     :initform nil :accessor redirect-fd)
   (op     :initarg :op     :initform nil :accessor redirect-op)
   (target :initarg :target :initform nil :accessor redirect-target)))
(defun make-redirect-node (&key fd op target)
  (make-instance 'redirect-node :fd fd :op op :target target))
(defun redirect-node-p (x) (typep x 'redirect-node))

(defclass assignment-node ()
  ((name  :initarg :name  :initform ""  :accessor assignment-name)
   (value :initarg :value :initform nil :accessor assignment-value)))
(defun make-assignment-node (&key (name "") value)
  (make-instance 'assignment-node :name name :value value))
(defun assignment-node-p (x) (typep x 'assignment-node))

;;; Statements & Commands

(defclass simple-command-node ()
  ((assignments :initarg :assignments :initform nil :accessor cmd-assignments)
   (words       :initarg :words       :initform nil :accessor cmd-words)
   (redirects   :initarg :redirects   :initform nil :accessor cmd-redirects)))
(defun make-simple-command-node (&key assignments words redirects)
  (make-instance 'simple-command-node :assignments assignments :words words :redirects redirects))
(defun simple-command-node-p (x) (typep x 'simple-command-node))

(defclass lisp-statement-node ()
  ((source    :initarg :source    :initform ""  :accessor lisp-source)
   (redirects :initarg :redirects :initform nil :accessor lisp-redirects)))
(defun make-lisp-statement-node (&key (source "") redirects)
  (make-instance 'lisp-statement-node :source source :redirects redirects))
(defun lisp-statement-node-p (x) (typep x 'lisp-statement-node))

(defclass pipeline-node ()
  ((commands  :initarg :commands  :initform nil :accessor pipeline-commands)
   (negated-p :initarg :negated-p :initform nil :accessor pipeline-negated-p)))
(defun make-pipeline-node (&key commands negated-p)
  (make-instance 'pipeline-node :commands commands :negated-p negated-p))
(defun pipeline-node-p (x) (typep x 'pipeline-node))

(defclass and-or-node ()
  ((op    :initarg :op    :initform :and :accessor and-or-op)
   (left  :initarg :left  :initform nil  :accessor and-or-left)
   (right :initarg :right :initform nil  :accessor and-or-right)))
(defun make-and-or-node (&key op left right)
  (make-instance 'and-or-node :op op :left left :right right))
(defun and-or-node-p (x) (typep x 'and-or-node))

(defclass list-node ()
  ((items :initarg :items :initform nil :accessor list-items)))
(defun make-list-node (&key items) (make-instance 'list-node :items items))
(defun list-node-p (x) (typep x 'list-node))

(defclass subshell-node ()
  ((body      :initarg :body      :initform nil :accessor subshell-body)
   (redirects :initarg :redirects :initform nil :accessor subshell-redirects)))
(defun make-subshell-node (&key body redirects)
  (make-instance 'subshell-node :body body :redirects redirects))
(defun subshell-node-p (x) (typep x 'subshell-node))

(defclass brace-group-node ()
  ((body      :initarg :body      :initform nil :accessor brace-body)
   (redirects :initarg :redirects :initform nil :accessor brace-redirects)))
(defun make-brace-group-node (&key body redirects)
  (make-instance 'brace-group-node :body body :redirects redirects))
(defun brace-group-node-p (x) (typep x 'brace-group-node))

(defclass if-node ()
  ((clauses   :initarg :clauses   :initform nil :accessor if-clauses)
   (else      :initarg :else      :initform nil :accessor if-else)
   (redirects :initarg :redirects :initform nil :accessor if-redirects)))
(defun make-if-node (&key clauses else redirects)
  (make-instance 'if-node :clauses clauses :else else :redirects redirects))
(defun if-node-p (x) (typep x 'if-node))

(defclass for-node ()
  ((var       :initarg :var       :initform ""  :accessor for-var)
   (words     :initarg :words     :initform nil :accessor for-words)
   (body      :initarg :body      :initform nil :accessor for-body)
   (redirects :initarg :redirects :initform nil :accessor for-redirects)))
(defun make-for-node (&key (var "") words body redirects)
  (make-instance 'for-node :var var :words words :body body :redirects redirects))
(defun for-node-p (x) (typep x 'for-node))

(defclass while-node ()
  ((cond      :initarg :cond      :initform nil :accessor while-cond)
   (body      :initarg :body      :initform nil :accessor while-body)
   (until-p   :initarg :until-p   :initform nil :accessor while-until-p)
   (redirects :initarg :redirects :initform nil :accessor while-redirects)))
(defun make-while-node (&key cond body until-p redirects)
  (make-instance 'while-node :cond cond :body body :until-p until-p :redirects redirects))
(defun while-node-p (x) (typep x 'while-node))

(defclass case-node ()
  ((word      :initarg :word      :initform nil :accessor case-word)
   (items     :initarg :items     :initform nil :accessor case-items)
   (redirects :initarg :redirects :initform nil :accessor case-redirects)))
(defun make-case-node (&key word items redirects)
  (make-instance 'case-node :word word :items items :redirects redirects))
(defun case-node-p (x) (typep x 'case-node))

(defclass function-def-node ()
  ((name      :initarg :name      :initform ""  :accessor func-name)
   (body      :initarg :body      :initform nil :accessor func-body)
   (redirects :initarg :redirects :initform nil :accessor func-redirects)))
(defun make-function-def-node (&key (name "") body redirects)
  (make-instance 'function-def-node :name name :body body :redirects redirects))
(defun function-def-node-p (x) (typep x 'function-def-node))

(defclass ext-test-node ()
  ((tokens    :initarg :tokens    :initform nil :accessor ext-test-tokens)
   (redirects :initarg :redirects :initform nil :accessor ext-test-redirects)))
(defun make-ext-test-node (&key tokens redirects)
  (make-instance 'ext-test-node :tokens tokens :redirects redirects))
(defun ext-test-node-p (x) (typep x 'ext-test-node))
