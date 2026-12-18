;;;; defcmd.lisp — Declarative Lisp commands with GNU-style argument parsing
;;;;
;;;; DEFCMD defines a shell command implemented in Lisp.  Its lambda list
;;;; describes the command line, and the parsed values are bound lexically
;;;; around the body:
;;;;
;;;;   (defcmd deploy ((target :required :doc "What to deploy")
;;;;                   (env :default "staging" :doc "Where to deploy it")
;;;;                   &rest extra
;;;;                   &key (dry-run nil :short #\n :flag t :doc "Only print the plan")
;;;;                        (jobs 4 :short #\j :type :integer :doc "Parallel jobs")
;;;;                        (output "table" :choices '("table" "json")))
;;;;     "Deploy TARGET to ENV."
;;;;     (values 0 (list target env extra dry-run jobs output)))
;;;;
;;;; registers the command "deploy", which the shell can then run as
;;;;
;;;;   deploy web prod -n --jobs=8 --output json a b
;;;;
;;;; Command-line rules (see PARSE-DEFCMD-ARGS):
;;;;   - options and positional words may be interleaved; "--" ends options;
;;;;   - value options: "--opt=val", "--opt val", "-s val", "-sval";
;;;;   - flags take no separate value: "--flag", "--no-flag", "-f", bundled
;;;;     "-fv" ("--flag=false" is accepted too);
;;;;   - "--help" and "-h" (unless an option claims #\h) request help;
;;;;   - a lone "-" and negative numbers such as "-3" are positional words
;;;;     unless an option claims that digit as its short name.

(in-package #:glish.defcmd)

;;; ------------------------------------------------------------------
;;; Data model & registry

(defvar *defcmds* (make-hash-table :test 'equal)
  "Registered Lisp commands: command name string -> DEFCMD-ENTRY.")

(defstruct defcmd-positional
  "One positional argument of a DEFCMD command."
  (var nil :type symbol)
  (name "" :type string)               ; display name, e.g. "TARGET"
  (required-p nil)
  (default nil)
  (type :string :type keyword)
  (choices nil :type list)
  (doc nil :type (or null string)))

(defstruct defcmd-option
  "One --long / -s option of a DEFCMD command."
  (var nil :type symbol)
  (long "" :type string)               ; without the leading "--"
  (short nil :type (or null character))
  (flag-p nil)
  (default nil)
  (type :string :type keyword)
  (choices nil :type list)
  (doc nil :type (or null string)))

(defstruct defcmd-entry
  "A registered DEFCMD command.  FN takes the alist returned by
PARSE-DEFCMD-ARGS and returns (values exit-code value) or a single value."
  (name "" :type string)
  (doc nil :type (or null string))
  (source nil :type (or null string))
  (positionals nil :type list)
  (options nil :type list)
  (rest-var nil :type symbol)
  (rest-doc nil :type (or null string))
  (fn nil :type (or null function)))

(defmethod print-object ((entry defcmd-entry) stream)
  (print-unreadable-object (entry stream :type t)
    (write-string (defcmd-entry-name entry) stream)))

(defun command-key (name)
  (etypecase name
    (string name)
    (symbol (string-downcase (symbol-name name)))))

(defun find-defcmd (name)
  "Return the DEFCMD-ENTRY registered as NAME, or NIL.
NAME may be a string (matched exactly), a symbol (matched by its lowercased
name) or an entry (returned as is)."
  (if (defcmd-entry-p name)
      name
      (values (gethash (command-key name) *defcmds*))))

(defun defcmd-names ()
  "Return the names of all registered Lisp commands, sorted."
  (sort (loop for key being the hash-keys of *defcmds* collect key) #'string<))

(defun ensure-entry (designator)
  (or (find-defcmd designator)
      (error "defcmd: no command named ~S" designator)))

(define-condition defcmd-usage-error (simple-error) ()
  (:documentation "Bad command-line input for a DEFCMD command."))

(defun usage-error (control &rest arguments)
  (error 'defcmd-usage-error :format-control control :format-arguments arguments))

(defun defcmd-arg-value (alist var)
  "Value of VAR in a parsed argument ALIST (used by DEFCMD expansions)."
  (cdr (assoc var alist :test #'eq)))

;;; ------------------------------------------------------------------
;;; Macro-expansion-time parsing of DEFCMD lambda lists

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *value-types* '(:string :integer :boolean :keyword)
    "Accepted :TYPE values for DEFCMD arguments and options.")

  (defparameter *positional-spec-keys* '(:required :default :type :choices :doc)
    "Keys accepted in a positional spec (TARGET :required :doc \"...\").")

  (defparameter *option-spec-keys* '(:short :flag :type :choices :doc :long)
    "Keys accepted after the default in an option spec (VAR DEFAULT &key ...).")

  (defun command-name-string (name)
    (let ((string (typecase name
                    (string name)
                    ((and symbol (not null)) (string-downcase (symbol-name name)))
                    (t (error "defcmd: command name must be a non-NIL symbol or a string, got ~S"
                              name)))))
      (when (or (string= string "")
                (find-if (lambda (c) (member c '(#\Space #\Tab #\Newline #\/))) string))
        (error "defcmd: invalid command name ~S" name))
      string))

  (defun check-spec-var (var context)
    (unless (and var
                 (symbolp var)
                 (not (keywordp var))
                 (not (constantp var))
                 (not (member var lambda-list-keywords)))
      (error "defcmd: invalid ~A variable ~S" context var))
    var)

  (defun check-value-type (type var)
    (unless (member type *value-types*)
      (error "defcmd: ~S has invalid :type ~S (expected one of ~{~S~^, ~})"
             var type *value-types*))
    type)

  (defun parse-positional-spec (spec)
    "Return a plist (:var :required-p :default :type :choices :doc) for SPEC,
either a bare symbol (a required string) or (VAR [:required [bool]] [:default form]
[:type type] [:choices form] [:doc string])."
    (if (symbolp spec)
        (list :var (check-spec-var spec "argument") :required-p t :default nil
              :type :string :choices nil :doc nil)
        (let ((var (check-spec-var (first spec) "argument"))
              (tail (rest spec))
              (required :unset)
              (default nil)
              (default-p nil)
              (type :string)
              (choices nil)
              (doc nil))
          (loop while tail
                do (let ((key (pop tail)))
                     (case key
                       (:required
                        ;; ":required" alone, or followed by an explicit boolean.
                        (if (and tail (not (member (first tail) *positional-spec-keys*)))
                            (setf required (and (pop tail) t))
                            (setf required t)))
                       ((:default :type :choices :doc)
                        (unless tail
                          (error "defcmd: argument ~S: ~S needs a value" var key))
                        (let ((value (pop tail)))
                          (ecase key
                            (:default (setf default value default-p t))
                            (:type (setf type value))
                            (:choices (setf choices value))
                            (:doc (setf doc value)))))
                       (t (error "defcmd: argument ~S: unknown key ~S (expected one of ~{~S~^, ~})"
                                 var key *positional-spec-keys*)))))
          (list :var var
                :required-p (if (eq required :unset) (not default-p) required)
                :default default
                :type (check-value-type type var)
                :choices choices
                :doc doc))))

  (defun parse-option-spec (spec)
    "Return a plist (:var :long :short :flag-p :default :type :choices :doc) for
SPEC, either a bare symbol (a string option defaulting to NIL) or
(VAR [DEFAULT] &key short flag type choices doc long)."
    (let* ((var (check-spec-var (if (consp spec) (first spec) spec) "option"))
           (tail (if (consp spec) (rest spec) nil))
           (default nil))
      (when (and tail (not (member (first tail) *option-spec-keys*)))
        (setf default (pop tail)))
      (unless (evenp (length tail))
        (error "defcmd: option ~S: odd number of keyword arguments in ~S" var tail))
      (loop for cell on tail by #'cddr
            for key = (first cell)
            unless (member key *option-spec-keys*)
              do (error "defcmd: option ~S: unknown key ~S (expected one of ~{~S~^, ~})"
                        var key *option-spec-keys*))
      (destructuring-bind (&key short flag type choices doc long) tail
        (let* ((short-char (typecase short
                             (null nil)
                             (character short)
                             ((string 1) (char short 0))
                             (t (error "defcmd: option ~S: :short must be a character, got ~S"
                                       var short))))
               (flag-p (or (and flag t) (eq type :boolean)))
               (value-type (or type (if flag-p :boolean :string)))
               (long-name (typecase long
                            (null (string-downcase (symbol-name var)))
                            (string long)
                            (symbol (string-downcase (symbol-name long)))
                            (t (error "defcmd: option ~S: :long must be a string, got ~S"
                                      var long)))))
          (check-value-type value-type var)
          (when (and flag-p (not (eq value-type :boolean)))
            (error "defcmd: option ~S: :flag t requires :type :boolean, got ~S" var value-type))
          (when (or (string= long-name "")
                    (char= (char long-name 0) #\-)
                    (find-if (lambda (c) (member c '(#\= #\Space #\Tab #\Newline))) long-name))
            (error "defcmd: option ~S: invalid long name ~S" var long-name))
          (when (string= long-name "help")
            (error "defcmd: option ~S: --help is reserved" var))
          (when (and short-char (not (alphanumericp short-char)))
            (error "defcmd: option ~S: short name ~S must be alphanumeric" var short-char))
          (list :var var :long long-name :short short-char :flag-p flag-p
                :default default :type value-type :choices choices :doc doc)))))

  (defun parse-rest-spec (spec)
    "Return a plist (:var :doc) for a &rest SPEC: VAR or (VAR :doc string)."
    (if (consp spec)
        (destructuring-bind (var &key doc) spec
          (list :var (check-spec-var var "&rest") :doc doc))
        (list :var (check-spec-var spec "&rest") :doc nil)))

  (defun parse-defcmd-lambda-list (specs)
    "Split SPECS into (values positionals rest options) of spec plists."
    (let ((state :positional)
          (positionals '())
          (options '())
          (rest nil))
      (dolist (item specs)
        (cond ((eq item '&key) (setf state :key))
              ((eq item '&rest)
               (when rest
                 (error "defcmd: more than one &rest in ~S" specs))
               (setf state :rest))
              ((and (symbolp item) (member item lambda-list-keywords))
               (error "defcmd: unsupported lambda-list keyword ~S (use &rest and &key)" item))
              (t
               (ecase state
                 (:positional (push (parse-positional-spec item) positionals))
                 (:rest (setf rest (parse-rest-spec item)
                              state :after-rest))
                 (:after-rest
                  (error "defcmd: &rest takes exactly one variable, got extra ~S" item))
                 (:key (push (parse-option-spec item) options))))))
      (when (eq state :rest)
        (error "defcmd: &rest needs a variable in ~S" specs))
      (values (nreverse positionals) rest (nreverse options))))

  (defun check-defcmd-duplicates (positionals rest options)
    (let ((vars (append (mapcar (lambda (p) (getf p :var)) positionals)
                        (and rest (list (getf rest :var)))
                        (mapcar (lambda (o) (getf o :var)) options))))
      (loop for (var . more) on vars
            when (member var more)
              do (error "defcmd: variable ~S is bound twice" var)))
    (let ((longs (mapcar (lambda (o) (getf o :long)) options)))
      (loop for (long . more) on longs
            when (member long more :test #'string=)
              do (error "defcmd: duplicate option --~A" long)))
    (let ((shorts (remove nil (mapcar (lambda (o) (getf o :short)) options))))
      (loop for (short . more) on shorts
            when (member short more)
              do (error "defcmd: duplicate short option -~C" short))))

  (defun split-defcmd-body (body)
    "Return (values docstring declarations forms) for a DEFCMD BODY."
    (let ((doc nil))
      (when (and (stringp (first body)) (rest body))
        (setf doc (pop body)))
      (let ((decls (loop while (and (consp (first body)) (eq (car (first body)) 'declare))
                         collect (pop body))))
        (values doc decls body))))

  (defun positional-constructor-form (p)
    `(make-defcmd-positional
      :var ',(getf p :var)
      :name ,(string-upcase (symbol-name (getf p :var)))
      :required-p ,(getf p :required-p)
      :default ,(getf p :default)
      :type ,(getf p :type)
      :choices ,(getf p :choices)
      :doc ,(getf p :doc)))

  (defun option-constructor-form (o)
    `(make-defcmd-option
      :var ',(getf o :var)
      :long ,(getf o :long)
      :short ,(getf o :short)
      :flag-p ,(getf o :flag-p)
      :default ,(getf o :default)
      :type ,(getf o :type)
      :choices ,(getf o :choices)
      :doc ,(getf o :doc))))

(defmacro defcmd (name (&rest specs) &body body)
  "Define and register the Lisp command NAME (a symbol, registered under its
lowercased name, or a string, registered verbatim).

SPECS, in order:
  positionals   TARGET                         a required string
                (TARGET :required :doc \"...\")  explicitly required
                (ENV :default \"all\" :type :string :choices '(...) :doc \"...\")
  &rest FILES   or &rest (FILES :doc \"...\"): the remaining positional words
  &key options  VAR, or (VAR DEFAULT &key short flag type choices doc long)
                :short #\\n     also accept -n
                :flag t        boolean flag: --x, --no-x, -n; no separate value
                :type          :string :integer :boolean :keyword
                               (default :boolean for flags, else :string)
                :choices '(..) accepted values (strings, keywords or numbers)
                :doc \"...\"     shown by --help
                :long \"name\"   long name (default: the lowercased VAR name)

DEFAULT, :choices and :doc forms are evaluated once, when the command is
defined.  An optional docstring may precede BODY.  BODY runs with every
positional, &rest and option variable bound, inside a block named NAME when
NAME is a symbol.  It returns (values exit-code value) with an integer
exit-code, or a single value, which means (values 0 value).  Returns the
DEFCMD-ENTRY."
  (let ((cmd-name (command-name-string name))
        (block-name (if (symbolp name) name nil)))
    (multiple-value-bind (positionals rest options) (parse-defcmd-lambda-list specs)
      (check-defcmd-duplicates positionals rest options)
      (multiple-value-bind (doc decls forms) (split-defcmd-body body)
        (let ((args (gensym "ARGS"))
              (vars (append (mapcar (lambda (p) (getf p :var)) positionals)
                            (and rest (list (getf rest :var)))
                            (mapcar (lambda (o) (getf o :var)) options))))
          `(setf (gethash ,cmd-name *defcmds*)
                 (make-defcmd-entry
                  :name ,cmd-name
                  :source ,(package-name *package*)
                  :doc ,doc
                  :positionals (list ,@(mapcar #'positional-constructor-form positionals))
                  :options (list ,@(mapcar #'option-constructor-form options))
                  :rest-var ',(and rest (getf rest :var))
                  :rest-doc ,(and rest (getf rest :doc))
                  :fn (lambda (,args)
                        (declare (ignorable ,args))
                        (let ,(mapcar (lambda (var) `(,var (defcmd-arg-value ,args ',var)))
                                      vars)
                          (declare (ignorable ,@vars))
                          ,@decls
                          (block ,block-name
                            ,@forms))))))))))

;;; ------------------------------------------------------------------
;;; Argument parsing

(defun find-long-option (entry long)
  (find long (defcmd-entry-options entry) :key #'defcmd-option-long :test #'string=))

(defun find-short-option (entry char)
  (find char (defcmd-entry-options entry) :key #'defcmd-option-short))

(defun negated-flag (entry name)
  "The flag option named by \"no-X\" in NAME, or NIL."
  (when (and (> (length name) 3) (string= "no-" name :end2 3))
    (let ((opt (find-long-option entry (subseq name 3))))
      (and opt (defcmd-option-flag-p opt) opt))))

(defun negative-number-word-p (entry arg)
  "True when ARG looks like \"-3\" and no option claims that digit."
  (and (>= (length arg) 2)
       (digit-char-p (char arg 1))
       (not (find-short-option entry (char arg 1)))
       t))

(defun choice-display (choice)
  (typecase choice
    (string choice)
    (symbol (string-downcase (symbol-name choice)))
    (t (princ-to-string choice))))

(defun choice-matches-p (raw value choice)
  (typecase choice
    (string (string= raw choice))
    (symbol (string-equal raw (symbol-name choice)))
    (t (equal value choice))))

(defun check-choices (raw value choices label)
  (when (and choices (notany (lambda (choice) (choice-matches-p raw value choice)) choices))
    (usage-error "invalid value '~A' for ~A (choose from: ~{~A~^, ~})"
                 raw label (mapcar #'choice-display choices))))

(defun parse-boolean-string (raw label)
  (let ((s (string-downcase raw)))
    (cond ((member s '("t" "true" "yes" "y" "on" "1") :test #'string=) t)
          ((member s '("nil" "false" "no" "n" "off" "0") :test #'string=) nil)
          (t (usage-error "~A expects a boolean (true/false), got '~A'" label raw)))))

(defun coerce-defcmd-value (raw type label)
  (ecase type
    (:string raw)
    (:integer
     (handler-case (parse-integer raw)
       (error () (usage-error "~A expects an integer, got '~A'" label raw))))
    (:keyword (intern (string-upcase raw) :keyword))
    (:boolean (parse-boolean-string raw label))))

(defun option-value (opt raw)
  (let* ((label (format nil "--~A" (defcmd-option-long opt)))
         (value (coerce-defcmd-value raw (defcmd-option-type opt) label)))
    (check-choices raw value (defcmd-option-choices opt) label)
    value))

(defun positional-value (p raw)
  (let* ((label (defcmd-positional-name p))
         (value (coerce-defcmd-value raw (defcmd-positional-type p) label)))
    (check-choices raw value (defcmd-positional-choices p) label)
    value))

(defun parse-defcmd-args (entry argv)
  "Parse ARGV, the words after the command name, for ENTRY (an entry or name).
Return :HELP when help was requested, else an alist of (VAR . VALUE) for every
positional, the &rest list and every option, with defaults filled in.
Non-string words are converted with PRINC-TO-STRING.  Signals a SIMPLE-ERROR
(of type DEFCMD-USAGE-ERROR) describing bad input."
  (let ((entry (ensure-entry entry))
        (args (map 'list (lambda (a) (if (stringp a) a (princ-to-string a))) argv))
        (given '())
        (words '())
        (options-done nil))
    (flet ((set-option (opt value)
             (push (cons (defcmd-option-var opt) value) given)))
      (loop while args
            do (let ((arg (pop args)))
                 (cond
                   (options-done (push arg words))
                   ((string= arg "--") (setf options-done t))
                   ((string= arg "--help") (return-from parse-defcmd-args :help))
                   ;; --long, --long=value, --no-flag
                   ((and (> (length arg) 2) (string= "--" arg :end2 2))
                    (let* ((eq-pos (position #\= arg))
                           (name (subseq arg 2 eq-pos))
                           (attached (and eq-pos (subseq arg (1+ eq-pos))))
                           (opt (find-long-option entry name))
                           (negated (and (null opt) (negated-flag entry name))))
                      (cond
                        (negated
                         (when attached
                           (usage-error "option '--~A' does not take a value" name))
                         (set-option negated nil))
                        ((null opt) (usage-error "unknown option '--~A'" name))
                        ((defcmd-option-flag-p opt)
                         (set-option opt (if attached (option-value opt attached) t)))
                        (attached (set-option opt (option-value opt attached)))
                        (args (set-option opt (option-value opt (pop args))))
                        (t (usage-error "option '--~A' requires a value" name)))))
                   ;; -s, -s value, -svalue, bundled flags -abc
                   ((and (> (length arg) 1)
                         (char= (char arg 0) #\-)
                         (not (negative-number-word-p entry arg)))
                    (loop for i from 1 below (length arg)
                          do (let* ((c (char arg i))
                                    (opt (find-short-option entry c)))
                               (cond
                                 ((and (null opt) (char= c #\h))
                                  (return-from parse-defcmd-args :help))
                                 ((null opt) (usage-error "unknown option '-~C'" c))
                                 ((defcmd-option-flag-p opt) (set-option opt t))
                                 (t
                                  ;; A value option consumes the rest of the
                                  ;; cluster, or else the next word.
                                  (let ((value (subseq arg (1+ i))))
                                    (when (and (plusp (length value)) (char= (char value 0) #\=))
                                      (setf value (subseq value 1)))
                                    (cond ((plusp (length value))
                                           (set-option opt (option-value opt value)))
                                          (args (set-option opt (option-value opt (pop args))))
                                          (t (usage-error "option '-~C' requires a value" c))))
                                  (return))))))
                   (t (push arg words)))))
      (let ((words (nreverse words))
            (result '())
            (missing '()))
        (dolist (p (defcmd-entry-positionals entry))
          (cond (words
                 (push (cons (defcmd-positional-var p) (positional-value p (pop words))) result))
                ((defcmd-positional-required-p p)
                 (push (defcmd-positional-name p) missing))
                (t
                 (push (cons (defcmd-positional-var p) (defcmd-positional-default p)) result))))
        (when missing
          (usage-error "missing required argument~P ~{~A~^, ~}"
                       (length missing) (reverse missing)))
        (let ((rest-var (defcmd-entry-rest-var entry)))
          (cond (rest-var (push (cons rest-var words) result))
                (words (usage-error "unexpected argument '~A'" (first words)))))
        (dolist (o (defcmd-entry-options entry))
          ;; GIVEN is newest-first, so the last occurrence on the line wins.
          (let ((seen (assoc (defcmd-option-var o) given :test #'eq)))
            (push (cons (defcmd-option-var o)
                        (if seen (cdr seen) (defcmd-option-default o)))
                  result)))
        (nreverse result)))))

;;; ------------------------------------------------------------------
;;; Help

(defun format-default (value)
  (typecase value
    (string (prin1-to-string value))
    (symbol (string-downcase (symbol-name value)))
    (t (princ-to-string value))))

(defun help-annotation (doc choices default-text)
  (let ((notes (append (and choices
                            (list (format nil "choices: ~{~A~^, ~}"
                                          (mapcar #'choice-display choices))))
                       (and default-text
                            (list (format nil "default: ~A" default-text))))))
    (cond ((and doc notes) (format nil "~A (~{~A~^; ~})" doc notes))
          (doc doc)
          (notes (format nil "(~{~A~^; ~})" notes))
          (t ""))))

(defun option-default-text (opt)
  (let ((default (defcmd-option-default opt)))
    (cond ((defcmd-option-flag-p opt) (and default "on"))
          ((null default) nil)
          (t (format-default default)))))

(defun option-help-left (opt)
  (let* ((long (defcmd-option-long opt))
         (long-part (if (defcmd-option-flag-p opt)
                        (format nil "--[no-]~A" long)
                        (format nil "--~A=~A" long (string-upcase long)))))
    (if (defcmd-option-short opt)
        (format nil "-~C, ~A" (defcmd-option-short opt) long-part)
        (format nil "    ~A" long-part))))

(defun rest-display-name (entry)
  (string-upcase (symbol-name (defcmd-entry-rest-var entry))))

(defun usage-line (entry)
  (with-output-to-string (s)
    (format s "Usage: ~A [OPTIONS]" (defcmd-entry-name entry))
    (dolist (p (defcmd-entry-positionals entry))
      (if (defcmd-positional-required-p p)
          (format s " ~A" (defcmd-positional-name p))
          (format s " [~A]" (defcmd-positional-name p))))
    (when (defcmd-entry-rest-var entry)
      (format s " [~A...]" (rest-display-name entry)))))

(defun write-help-row (stream row width)
  (destructuring-bind (left right) row
    (if (string= right "")
        (format stream "  ~A~%" left)
        (format stream "  ~vA  ~A~%" width left right))))

(defun format-defcmd-help (entry &optional (stream *standard-output*))
  "Print usage, docstring, arguments and options of ENTRY (an entry or name)."
  (let* ((entry (ensure-entry entry))
         (arg-rows
           (append
            (mapcar (lambda (p)
                      (list (defcmd-positional-name p)
                            (help-annotation (defcmd-positional-doc p)
                                             (defcmd-positional-choices p)
                                             (and (not (defcmd-positional-required-p p))
                                                  (defcmd-positional-default p)
                                                  (format-default (defcmd-positional-default p))))))
                    (defcmd-entry-positionals entry))
            (and (defcmd-entry-rest-var entry)
                 (list (list (format nil "~A..." (rest-display-name entry))
                             (help-annotation (defcmd-entry-rest-doc entry) nil nil))))))
         (option-rows
           (append
            (mapcar (lambda (o)
                      (list (option-help-left o)
                            (help-annotation (defcmd-option-doc o)
                                             (and (not (defcmd-option-flag-p o))
                                                  (defcmd-option-choices o))
                                             (option-default-text o))))
                    (defcmd-entry-options entry))
            (list (list (if (find-short-option entry #\h) "    --help" "-h, --help")
                        "Show this help and exit"))))
         (width (reduce #'max (append arg-rows option-rows)
                        :key (lambda (row) (length (first row)))
                        :initial-value 0)))
    (format stream "~A~%" (usage-line entry))
    (when (defcmd-entry-doc entry)
      (format stream "~%~A~%" (defcmd-entry-doc entry)))
    (when arg-rows
      (format stream "~%Arguments:~%")
      (dolist (row arg-rows)
        (write-help-row stream row width)))
    (format stream "~%Options:~%")
    (dolist (row option-rows)
      (write-help-row stream row width))
    nil))

;;; ------------------------------------------------------------------
;;; Invocation

(defun normalize-defcmd-results (results)
  "Map the body's value list to (values exit-code value)."
  (if (and (rest results) (integerp (first results)))
      (values (first results) (second results))
      (values 0 (first results))))

(defun call-defcmd (entry argv &key (out-stream *standard-output*) (err-stream *error-output*))
  "Run ENTRY (an entry or name) on ARGV, the words after the command name.
--help / -h prints help to OUT-STREAM and returns (values 0 nil).  A usage error
prints \"glish: NAME: message\" to ERR-STREAM and returns (values 2 nil).
Otherwise the body runs with *STANDARD-OUTPUT* bound to OUT-STREAM and
*ERROR-OUTPUT* to ERR-STREAM, and (values exit-code value) is returned."
  (let* ((entry (ensure-entry entry))
         (out (or out-stream *standard-output*))
         (err (or err-stream *error-output*))
         (parsed (handler-case (parse-defcmd-args entry argv)
                   (defcmd-usage-error (condition)
                     (format err "glish: ~A: ~A~%" (defcmd-entry-name entry) condition)
                     (return-from call-defcmd (values 2 nil))))))
    (when (eq parsed :help)
      (format-defcmd-help entry out)
      (return-from call-defcmd (values 0 nil)))
    (normalize-defcmd-results
     (let ((*standard-output* out)
           (*error-output* err))
       (multiple-value-list (funcall (defcmd-entry-fn entry) parsed))))))

;;; ------------------------------------------------------------------
;;; Completion

(defun prefix-p (prefix string)
  (and (<= (length prefix) (length string))
       (string= prefix string :end2 (length prefix))))

(defun defcmd-flag-completions (name prefix)
  "Sorted option spellings (--opt, --no-flag, -s, --help, -h) of the command
NAME that start with PREFIX.  NIL when NAME is not a registered command."
  (let ((entry (find-defcmd name))
        (prefix (or prefix "")))
    (when entry
      (let ((candidates (list "--help")))
        (unless (find-short-option entry #\h)
          (push "-h" candidates))
        (dolist (o (defcmd-entry-options entry))
          (push (format nil "--~A" (defcmd-option-long o)) candidates)
          (when (defcmd-option-flag-p o)
            (push (format nil "--no-~A" (defcmd-option-long o)) candidates))
          (when (defcmd-option-short o)
            (push (format nil "-~C" (defcmd-option-short o)) candidates)))
        (sort (remove-duplicates
               (remove-if-not (lambda (candidate) (prefix-p prefix candidate)) candidates)
               :test #'string=)
              #'string<)))))

(defun completion-option (entry spelling)
  "Resolve long, negated and short option spellings, excluding automatic help."
  (if (prefix-p "--" spelling)
      (let ((name (subseq spelling 2)))
        (or (find-long-option entry name) (negated-flag entry name)))
      (when (= 2 (length spelling))
        (find-short-option entry (char spelling 1)))))

(defun completion-argument (entry words)
  "Return the positional index, any pending value option and whether options
are still allowed after WORDS. Never coerce or evaluate partially typed input."
  (let ((index 0) (pending nil) (options-p t))
    (dolist (word words)
      (cond (pending (setf pending nil))
            ((or (not options-p) (< (length word) 2)
                 (char/= #\- (char word 0)) (negative-number-word-p entry word))
             (incf index))
            ((string= "--" word) (setf options-p nil))
            ((prefix-p "--" word)
             (unless (find #\= word)
               (let ((opt (completion-option entry word)))
                 (when (and opt (not (defcmd-option-flag-p opt)))
                   (setf pending opt)))))
            (t
             ;; The first value-taking short option consumes the rest of its
             ;; cluster, or the next word if there is nothing left.
             (loop for i from 1 below (length word)
                   for opt = (find-short-option entry (char word i))
                   when (and opt (not (defcmd-option-flag-p opt)))
                     do (when (= (1+ i) (length word)) (setf pending opt))
                        (return)))))
    (values index pending options-p)))
