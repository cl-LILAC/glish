;;;; completion-providers.lisp — Metadata for the editor and other completion clients

(in-package #:glish.complete)

(defstruct candidate
  (text "" :type string)
  (kind :path :type keyword)
  source usage doc options subcommands
  ;; Retain the symbol, not its value. On a bare ,( Tab there may be thousands
  ;; of matches. Only look up argument lists and documentation on demand.
  symbol)

(defun prefix-p (prefix string)
  (and (<= (length prefix) (length string))
       (string= prefix string :end2 (length prefix))))

(defun integration-kind (name)
  (cond ((or (prefix-p "GENERIX" name) (prefix-p "GLISH.GENERIX" name)) :generix)
        ((or (prefix-p "LILAC" name) (prefix-p "GLISH.LILAC" name)) :lilac-os)
        ((or (prefix-p "CL-SIDE2" name) (prefix-p "GLISH.SIDE2" name)) :side2)))

(defun candidate-signature (item)
  "Shell usage or a live Lisp call signature, falling back to the insertion text."
  (or (candidate-usage item)
      (when (member (candidate-kind item) '(:lisp-fn :lisp-macro))
        (ignore-errors
          (let ((*print-case* :downcase) (*print-pretty* nil)
                (*print-level* 4) (*print-length* 20) (*print-circle* t))
            (format nil "(~A~{ ~A~})" (candidate-text item)
                    (sb-introspect:function-lambda-list (candidate-symbol item))))))
      (candidate-text item)))

(defun candidate-summary (item)
  "One compact paragraph. Do not print variable values or invoke a command."
  (let* ((symbol (candidate-symbol item))
         (doc (or (candidate-doc item)
                  (and symbol (ignore-errors
                                (documentation symbol (if (fboundp symbol) 'function 'variable)))))))
    (when (stringp doc)
      (string-trim '(#\Space #\Tab #\Newline #\Return)
                   (subseq doc 0 (min 480 (or (search (format nil "~%~%") doc)
                                              (length doc))))))))

(defun symbol-candidate (symbol text)
  (make-candidate :text text :symbol symbol
                  :source (package-name (symbol-package symbol))
                  :kind (cond ((macro-function symbol) :lisp-macro)
                              ((fboundp symbol) :lisp-fn)
                              (t :lisp-var))))

(defun package-candidate (pkg name &key shell-p)
  (make-candidate :text (concatenate 'string (if shell-p ",(" "") (string-downcase name) ":")
                  :source (package-name pkg)
                  :kind (or (integration-kind (package-name pkg)) :package)
                  :doc (or (documentation pkg t) "Tab after the colon to browse exported symbols.")))

(defun builtin-candidate (name)
  (make-candidate :text name :kind :builtin :source "GLISH.BUILTINS"
                  :usage (gethash name glish.builtins::*builtin-usage*)
                  :doc (documentation (glish.builtins:find-builtin name) 'function)))

;;; DEFCMD's help and completion share the same usage and option formatters.

(defun positional-choices (arg)
  (when arg
    (mapcar #'glish.defcmd::choice-display (glish.defcmd::defcmd-positional-choices arg))))

(defun defcmd-candidate (entry)
  (let ((source (glish.defcmd:defcmd-entry-source entry)))
    (make-candidate
     :text (glish.defcmd:defcmd-entry-name entry)
     :kind (or (and source (integration-kind source)) :defcmd)
     :source source :usage (glish.defcmd::usage-line entry)
     :doc (glish.defcmd:defcmd-entry-doc entry)
     :options (glish.defcmd:defcmd-flag-completions entry "--")
     :subcommands (positional-choices (first (glish.defcmd:defcmd-entry-positionals entry))))))

(defun option-candidate (entry spelling &optional (text spelling))
  (let* ((option (glish.defcmd::completion-option entry spelling))
         (syntax (if option
                     (string-left-trim " " (glish.defcmd::option-help-left option))
                     spelling)))
    (make-candidate
     :text text :kind :option :source (glish.defcmd:defcmd-entry-source entry)
     :usage (format nil "~A  ~A" (glish.defcmd:defcmd-entry-name entry) syntax)
     :doc (if option
              (glish.defcmd::help-annotation
               (glish.defcmd::defcmd-option-doc option)
               (glish.defcmd::defcmd-option-choices option)
               (glish.defcmd::option-default-text option))
              "Show this help and exit."))))

(defun defcmd-arguments (entry words prefix)
  "Match flags, value choices and positional choices (including subcommands).
Return a second value when ordinary file completion also makes sense."
  (multiple-value-bind (index pending options-p)
      (glish.defcmd::completion-argument entry words)
    (let* ((pos (nth index (glish.defcmd:defcmd-entry-positionals entry)))
           (equals (and options-p (not pending) (prefix-p "-" prefix) (position #\= prefix)))
           (spelling (when equals (subseq prefix 0 equals)))
           (option (or pending (and spelling (glish.defcmd::completion-option entry spelling))))
           (flags (and options-p (not option)
                       (or (prefix-p "-" prefix) (zerop (length prefix)))
                       (mapcar (lambda (flag) (option-candidate entry flag))
                               (glish.defcmd:defcmd-flag-completions entry prefix))))
           (choices (if option
                        (mapcar #'glish.defcmd::choice-display
                                (glish.defcmd::defcmd-option-choices option))
                        (positional-choices pos))))
      (values
       (nconc flags
              (loop for choice in choices
                    for text = (if equals (concatenate 'string spelling "=" choice) choice)
                    when (prefix-p prefix text)
                      collect (if option
                                  (option-candidate
                                   entry (format nil "--~A" (glish.defcmd::defcmd-option-long option))
                                   text)
                                  (make-candidate
                                   :text text :kind (if (zerop index) :subcommand :argument)
                                   :source (glish.defcmd:defcmd-entry-source entry)
                                   :usage (glish.defcmd::usage-line entry)
                                   :doc (or (glish.defcmd::defcmd-positional-doc pos)
                                            (glish.defcmd:defcmd-entry-doc entry))))))
       (and (null choices) (or option pos (glish.defcmd::defcmd-entry-rest-var entry)))))))

(defun command-candidates (prefix state)
  ;; Keep the first definition of a name, in shell resolution order.
  (let ((items nil))
    (flet ((names (table kind summary)
             (loop for name being the hash-keys of table
                   when (prefix-p prefix name)
                     do (push (make-candidate :text name :kind kind :source "glish"
                                              :doc summary) items))))
      (when state
        (names (glish.env:shell-aliases state) :alias "Shell alias. Use alias NAME to inspect it."))
      (dolist (name (glish.defcmd:defcmd-names))
        (when (prefix-p prefix name)
          (push (defcmd-candidate (glish.defcmd:find-defcmd name)) items)))
      (dolist (name (glish.builtins:builtin-names))
        (when (prefix-p prefix name)
          (push (builtin-candidate name) items)))
      (when state
        (names (glish.env:shell-functions state) :function "Shell function."))
      ;; At a shell prompt a package prefix needs a Lisp opener. Offer the
      ;; jump only for recognizable integration prefixes, never on empty Tab.
      (when (>= (length prefix) 3)
        (dolist (pkg (list-all-packages))
          (let ((name (package-name pkg)))
            (when (and (or (integration-kind name) (prefix-p "GLISH." name))
                       (prefix-p prefix (string-downcase name)))
              (push (package-candidate pkg name :shell-p t) items)))))
      (dolist (name (glish.builtins:path-command-names state))
        (when (prefix-p prefix name)
          (push (make-candidate :text name :kind :external :source "$PATH"
                                :doc "External executable.") items))))
    (nreverse items)))

;;; Optional desktop/workbench integration. Inspect data already in the image.
;;; Never load systems, connect sockets, call handlers or READ terminal input.

(defun registry-candidates (package prefix)
  "String and keyword keys from a loaded command dispatcher's registry."
  (let ((source (package-name package))
        (items nil))
    (dolist (name '("*COMMANDS*" "*COMMAND-REGISTRY*" "*DESKTOP-COMMANDS*" "*WORKBENCH-COMMANDS*"))
      (let* ((symbol (find-symbol name package))
             (table (and symbol (boundp symbol) (symbol-value symbol))))
        (when (hash-table-p table)
          (maphash
           (lambda (key descriptor)
             (when (or (stringp key) (keywordp key))
               (let* ((*print-case* :downcase)
                      (text (prin1-to-string key)))
                 (when (or (prefix-p prefix text) (and (stringp key) (prefix-p prefix key)))
                   (push (make-candidate
                          :text text :kind (integration-kind source) :source source
                          :usage (and (consp descriptor)
                                      (let ((usage (ignore-errors (getf descriptor :usage))))
                                        (and (stringp usage) usage)))
                          :doc (typecase descriptor
                                 (string descriptor)
                                 (function (documentation descriptor 'function))
                                 (cons (ignore-errors (or (getf descriptor :doc)
                                                          (getf descriptor :description))))))
                         items)))))
           table))))
    items))

(defun dispatcher-package (text start)
  "Recognize a qualified dispatcher in first argument position."
  (let* ((end (position-if-not (lambda (ch) (member ch '(#\Space #\Tab #\Newline)))
                               text :end start :from-end t))
         (open (and end (position #\( text :end end :from-end t)))
         (colon (and open (position #\: text :start open :end end))))
    (when (and colon (< (1+ end) start))
      (let* ((pkg (find-package (string-upcase (subseq text (1+ open) colon))))
             (name (string-upcase (string-left-trim ":" (subseq text colon (1+ end)))))
             (symbol (and pkg (find-symbol name pkg))))
        (when (and symbol (fboundp symbol) (integration-kind (package-name pkg))
                   (member name '("RUN-COMMAND" "EXECUTE-COMMAND" "INVOKE-COMMAND" "DISPATCH-COMMAND")
                           :test #'string=))
          pkg)))))

(defun lisp-candidates (text start cursor &optional dispatcher)
  (let* ((token (subseq text start cursor))
         (colon (position #\: token))
         (items (and dispatcher (ignore-errors (registry-candidates dispatcher token)))))
    (cond
      (items items)
      (colon
       (let* ((double-p (eql #\: (when (< (1+ colon) (length token)) (char token (1+ colon)))))
              (split (+ colon (if double-p 2 1)))
              (qualifier (subseq token 0 split))
              (prefix (string-upcase (subseq token split)))
              (pkg (find-package (if (zerop colon) "KEYWORD" (string-upcase (subseq token 0 colon))))))
         (when pkg
           (flet ((consider (sym)
                    (when (prefix-p prefix (symbol-name sym))
                      (push (symbol-candidate sym (concatenate 'string qualifier
                                                               (string-downcase (symbol-name sym))))
                            items))))
             (if double-p
                 (do-symbols (s pkg)
                   (when (eq (symbol-package s) pkg) (consider s)))
                 (do-external-symbols (s pkg) (consider s)))))
         items))
      (t
       (let ((up (string-upcase token))
             (user (find-package "GLISH-USER")))
         (do-symbols (sym user)
           (when (and (prefix-p up (symbol-name sym)) (or (fboundp sym) (boundp sym)))
             (push (symbol-candidate sym (string-downcase (symbol-name sym))) items)))
         (when (plusp (length up))
           (dolist (pkg (list-all-packages))
             (let ((name (package-name pkg)))
               (dolist (alias (cons name (package-nicknames pkg)))
                 (when (prefix-p up alias)
                   (push (package-candidate pkg alias) items)))
               ;; Discover interfaces by operation name too, even if the user
               ;; doesn't know the package. Insert a usable qualified name.
               (when (or (integration-kind name) (prefix-p "GLISH" name))
                 (do-external-symbols (sym pkg)
                   (when (and (prefix-p up (symbol-name sym))
                              (or (fboundp sym) (boundp sym))
                              (not (eq sym (find-symbol (symbol-name sym) user))))
                     (push (symbol-candidate sym (format nil "~(~A:~A~)" name (symbol-name sym)))
                           items)))))))
         items)))))
