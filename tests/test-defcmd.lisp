;;;; test-defcmd.lisp — Tests for glish.defcmd (DEFCMD commands and argv parsing)
;;;;
;;;; Standalone:  sbcl --non-interactive --load tests/test-defcmd.lisp
;;;; Loads lisp/package.lisp and lisp/defcmd.lisp itself when the glish system
;;;; is not already loaded (defcmd.lisp needs nothing but CL).

(in-package #:cl-user)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (let ((here (or *compile-file-truename* *load-truename*)))
    (unless (find-package '#:glish.defcmd)
      (load (merge-pathnames "../lisp/package.lisp" here)))
    (unless (fboundp (find-symbol "CALL-DEFCMD" '#:glish.defcmd))
      (load (merge-pathnames "../lisp/defcmd.lisp" here)))))

(defpackage #:glish.test-defcmd
  (:use #:cl #:glish.defcmd)
  (:export #:run-defcmd-tests))

(in-package #:glish.test-defcmd)

(defvar *pass-count* 0)
(defvar *fail-count* 0)

(defmacro check (name form)
  `(handler-case
       (if ,form
           (incf *pass-count*)
           (progn
             (incf *fail-count*)
             (format *error-output* "  FAIL: ~A~%" ,name)))
     (error (e)
       (incf *fail-count*)
       (format *error-output* "  ERROR in ~A: ~A~%" ,name e))))

;;; ------------------------------------------------------------------
;;; Helpers

(defun contains (haystack needle)
  (and (stringp haystack) (search needle haystack) t))

(defun run (name &rest argv)
  "Run the defcmd NAME on ARGV, capturing both streams.
Returns a plist (:name :code :value :out :err)."
  (let ((out (make-string-output-stream))
        (err (make-string-output-stream)))
    (multiple-value-bind (code value)
        (call-defcmd (find-defcmd name) argv :out-stream out :err-stream err)
      (list :name name
            :code code
            :value value
            :out (get-output-stream-string out)
            :err (get-output-stream-string err)))))

(defun r-code (r) (getf r :code))
(defun r-value (r) (getf r :value))
(defun r-out (r) (getf r :out))
(defun r-err (r) (getf r :err))
(defun r-get (r key) (getf (r-value r) key))

(defun usage-failure-p (r &optional needle)
  "True when R failed with exit 2, no value, no stdout and a glish: NAME: message."
  (and (eql (r-code r) 2)
       (null (r-value r))
       (string= (r-out r) "")
       (contains (r-err r) (format nil "glish: ~A: " (getf r :name)))
       (or (null needle) (contains (r-err r) needle))))

(defun sorted-p (strings)
  (equal strings (sort (copy-list strings) #'string<)))

(defun lines-of (text)
  (count #\Newline text))

;;; ------------------------------------------------------------------
;;; Commands under test (installed afresh by every run)

(defun install-test-commands ()
  (defcmd greet ((name :required :doc "Who to greet")
                 (greeting :default "Hello" :doc "Greeting word")
                 &key
                 (loud nil :short #\l :flag t :doc "Shout the greeting")
                 (count 1 :short #\c :type :integer :doc "Times to repeat")
                 (mode "text" :short #\m :choices '("text" "json") :doc "Output mode"))
    "Greet NAME, optionally loudly and repeatedly."
    (let ((line (format nil "~A, ~A!" greeting name)))
      (when loud
        (setf line (string-upcase line)))
      (loop repeat count do (write-line line))
      (list :name name :greeting greeting :loud loud :count count :mode mode)))

  (defcmd cat-files (&rest (files :doc "Files to list")
                     &key
                     (number nil :short #\n :flag t :doc "Number lines")
                     (verbose nil :short #\v :flag t :doc "Be chatty")
                     (color t :flag t :doc "Colorize output"))
    "List FILES."
    (values 0 (list :files files :number number :verbose verbose :color color)))

  (defcmd show-level (&key (level :info :short #\L :type :keyword
                                 :choices '(:info :debug :trace) :doc "Log level"))
    level)

  (defcmd add-ints ((a :required :type :integer :doc "First addend")
                    (b :required :type :integer :doc "Second addend"))
    "Add two integers; exit 1 when the sum is negative."
    (let ((sum (+ a b)))
      (values (if (minusp sum) 1 0) sum)))

  (defcmd early-exit (&key (stop nil :flag t))
    (when stop
      (return-from early-exit (values 7 :stopped)))
    :ran)

  (defcmd human (&key (human nil :short #\h :flag t :doc "Human-readable sizes"))
    human)

  (defcmd just-number ()
    42)

  (defcmd two-strings ()
    (values "a" "b"))

  (defcmd warn-cmd ()
    (format *error-output* "careful~%")
    (values 1 :warned)))

;;; ------------------------------------------------------------------
;;; Tests

;; Keep individual compiler components small for make test's 256 MiB SBCL heap.
(defun test-positionals ()
  ;; 1. Registry & entry structure
  (let ((e (find-defcmd "greet")))
    (check "find-defcmd by string" (typep e 'defcmd-entry))
    (check "find-defcmd by symbol" (eq e (find-defcmd 'greet)))
    (check "find-defcmd unknown -> NIL" (null (find-defcmd "no-such-defcmd-xyz")))
    (check "*defcmds* is an EQUAL hash table"
           (and (hash-table-p *defcmds*) (eq (hash-table-test *defcmds*) 'equal)))
    (check "*defcmds* keyed by lowercase name" (eq (gethash "greet" *defcmds*) e))
    (check "entry name" (equal (defcmd-entry-name e) "greet"))
    (check "entry doc" (equal (defcmd-entry-doc e) "Greet NAME, optionally loudly and repeatedly."))
    (check "entry has 2 positionals" (= (length (defcmd-entry-positionals e)) 2))
    (check "entry has 3 options" (= (length (defcmd-entry-options e)) 3))
    (check "entry fn is a function" (functionp (defcmd-entry-fn e)))
    (check "entry without docstring has NIL doc" (null (defcmd-entry-doc (find-defcmd "show-level"))))
    (let ((names (defcmd-names)))
      (check "defcmd-names lists test commands"
             (and (member "greet" names :test #'string=)
                  (member "cat-files" names :test #'string=)
                  (member "add-ints" names :test #'string=)
                  t))
      (check "defcmd-names is sorted" (sorted-p names))))

  ;; 2. Positionals: required, default, override, missing, too many, integer
  (let ((r (run "greet" "World")))
    (check "greet World exits 0" (eql (r-code r) 0))
    (check "required positional bound" (equal (r-get r :name) "World"))
    (check "optional positional takes default" (equal (r-get r :greeting) "Hello"))
    (check "options take defaults"
           (and (null (r-get r :loud)) (eql (r-get r :count) 1) (equal (r-get r :mode) "text")))
    (check "body output goes to out-stream" (string= (r-out r) (format nil "Hello, World!~%")))
    (check "nothing on err-stream" (string= (r-err r) "")))
  (let ((r (run "greet" "World" "Hi")))
    (check "optional positional overridden" (equal (r-get r :greeting) "Hi"))
    (check "override used by body" (string= (r-out r) (format nil "Hi, World!~%"))))
  (check "missing required positional -> exit 2"
         (usage-failure-p (run "greet") "missing required argument NAME"))
  (check "both missing positionals reported"
         (usage-failure-p (run "add-ints") "missing required arguments A, B"))
  (check "extra positional rejected without &rest"
         (usage-failure-p (run "add-ints" "1" "2" "3") "unexpected argument '3'"))
  (let ((r (run "add-ints" "-3" "5")))
    (check "negative numbers are positional and integer-coerced"
           (and (eql (r-code r) 0) (eql (r-value r) 2))))
  (check "integer positional rejects junk"
         (usage-failure-p (run "add-ints" "x" "1") "A expects an integer, got 'x'"))

  ;; 3. &rest
  (check "&rest collects remaining words"
         (equal (r-get (run "cat-files" "a" "b" "c") :files) '("a" "b" "c")))
  (check "&rest empty -> NIL" (null (r-get (run "cat-files") :files)))
  (check "lone - is a positional word" (equal (r-get (run "cat-files" "-") :files) '("-")))
  (let ((r (run "cat-files" "a" "-n" "b")))
    (check "options interleave with &rest words"
           (and (equal (r-get r :files) '("a" "b")) (eq (r-get r :number) t)))))

(defun test-option-values ()
  ;; 4. Boolean flags
  (check "--loud sets T" (eq (r-get (run "greet" "World" "--loud") :loud) t))
  (check "-l sets T" (eq (r-get (run "greet" "World" "-l") :loud) t))
  (check "--no-loud after --loud sets NIL (last wins)"
         (null (r-get (run "greet" "World" "--loud" "--no-loud") :loud)))
  (check "--loud=false sets NIL" (null (r-get (run "greet" "World" "--loud=false") :loud)))
  (check "--loud=maybe rejected" (usage-failure-p (run "greet" "World" "--loud=maybe") "boolean"))
  (check "--no-loud=x rejected"
         (usage-failure-p (run "greet" "World" "--no-loud=x") "does not take a value"))
  (check "flag changes body behaviour"
         (string= (r-out (run "greet" "World" "-l")) (format nil "HELLO, WORLD!~%")))
  (check "flag default T" (eq (r-get (run "cat-files") :color) t))
  (check "--no-color clears a default-T flag" (null (r-get (run "cat-files" "--no-color") :color)))
  (let ((r (run "cat-files" "-nv" "x")))
    (check "bundled short flags -nv"
           (and (eq (r-get r :number) t) (eq (r-get r :verbose) t)
                (equal (r-get r :files) '("x")))))
  (let ((r (run "greet" "World" "-lc" "3")))
    (check "bundle ending in value option takes next word"
           (and (eq (r-get r :loud) t) (eql (r-get r :count) 3) (= (lines-of (r-out r)) 3))))
  (check "bundle with attached value -lc3" (eql (r-get (run "greet" "World" "-lc3") :count) 3))

  ;; 5. Integer options
  (dolist (argv '(("--count=5") ("--count" "5") ("-c" "5") ("-c5")))
    (let ((r (apply #'run "greet" "World" argv)))
      (check (format nil "~{~A~^ ~} -> integer 5" argv)
             (and (eql (r-code r) 0) (eql (r-get r :count) 5)))))
  (check "--count=5 repeats 5 times" (= (lines-of (r-out (run "greet" "World" "--count=5"))) 5))
  (check "--count=abc rejected"
         (usage-failure-p (run "greet" "World" "--count=abc") "--count expects an integer, got 'abc'"))
  (check "--count without value rejected"
         (usage-failure-p (run "greet" "World" "--count") "option '--count' requires a value"))
  (check "-c without value rejected"
         (usage-failure-p (run "greet" "World" "-c") "option '-c' requires a value"))

  ;; 6. :choices and :keyword
  (check "--mode=json accepted" (equal (r-get (run "greet" "World" "--mode=json") :mode) "json"))
  (check "-m text accepted" (equal (r-get (run "greet" "World" "-m" "text") :mode) "text"))
  (let ((r (run "greet" "World" "--mode" "xml")))
    (check "--mode xml rejected" (usage-failure-p r "invalid value 'xml' for --mode"))
    (check "rejection lists the choices" (contains (r-err r) "text, json")))
  (check ":keyword default" (eq (r-value (run "show-level")) :info))
  (check "--level=debug -> :DEBUG" (eq (r-value (run "show-level" "--level=debug")) :debug))
  (check "-L TRACE -> :TRACE" (eq (r-value (run "show-level" "-L" "TRACE")) :trace))
  (check ":keyword choices rejected"
         (usage-failure-p (run "show-level" "--level=loud") "invalid value 'loud'"))

  ;; 7. -- ends option parsing
  (let ((r (run "cat-files" "-n" "--" "-v" "--verbose")))
    (check "-- makes later words positional"
           (and (eq (r-get r :number) t)
                (null (r-get r :verbose))
                (equal (r-get r :files) '("-v" "--verbose")))))
  (check "-- lets a positional look like an option"
         (let ((r (run "greet" "--" "--loud")))
           (and (equal (r-get r :name) "--loud") (null (r-get r :loud)))))
  (check "-- then --help is a word, not help"
         (equal (r-get (run "cat-files" "--" "--help") :files) '("--help"))))

(defun test-help-and-results ()
  ;; 8. Help
  (let ((r (run "greet" "--help")))
    (check "--help exits 0 with NIL value" (and (eql (r-code r) 0) (null (r-value r))))
    (check "--help ignores missing required args" (string= (r-err r) ""))
    (check "help usage line"
           (contains (r-out r) "Usage: greet [OPTIONS] NAME [GREETING]"))
    (check "help shows docstring"
           (contains (r-out r) "Greet NAME, optionally loudly and repeatedly."))
    (check "help Arguments section" (contains (r-out r) "Arguments:"))
    (check "help Options section" (contains (r-out r) "Options:"))
    (check "help argument doc" (contains (r-out r) "Who to greet"))
    (check "help positional default" (contains (r-out r) "default: \"Hello\""))
    (check "help flag spelling" (contains (r-out r) "-l, --[no-]loud"))
    (check "help value option spelling" (contains (r-out r) "-c, --count=COUNT"))
    (check "help option default" (contains (r-out r) "Times to repeat (default: 1)"))
    (check "help choices" (contains (r-out r) "choices: text, json"))
    (check "help lists -h, --help" (contains (r-out r) "-h, --help"))
    (check "--help does not run the body" (not (contains (r-out r) "Hello, World"))))
  (let ((r (run "greet" "-h")))
    (check "-h prints help" (and (eql (r-code r) 0) (contains (r-out r) "Usage: greet"))))
  (check "--help after other words still helps"
         (contains (r-out (run "greet" "World" "--help")) "Usage: greet"))
  (let ((s (with-output-to-string (out)
             (format-defcmd-help (find-defcmd "cat-files") out))))
    (check "format-defcmd-help shows &rest in usage"
           (contains s "Usage: cat-files [OPTIONS] [FILES...]"))
    (check "format-defcmd-help shows &rest doc" (contains s "Files to list"))
    (check "format-defcmd-help shows default-on flag" (contains s "default: on")))
  (check "format-defcmd-help accepts a name"
         (contains (with-output-to-string (out) (format-defcmd-help "add-ints" out))
                   "Usage: add-ints [OPTIONS] A B"))
  (let ((r (run "human" "-h")))
    (check "-h claimed by an option is that option"
           (and (eql (r-code r) 0) (eq (r-value r) t) (string= (r-out r) ""))))
  (let ((r (run "human" "--help")))
    (check "--help still works when -h is claimed"
           (and (eql (r-code r) 0) (contains (r-out r) "Usage: human")))
    (check "claimed -h shown on the option, not on --help"
           (and (contains (r-out r) "-h, --[no-]human")
                (not (contains (r-out r) "-h, --help")))))

  ;; 9. Unknown options
  (check "unknown long option -> exit 2"
         (usage-failure-p (run "greet" "World" "--bogus") "unknown option '--bogus'"))
  (check "unknown short option -> exit 2"
         (usage-failure-p (run "greet" "World" "-z") "unknown option '-z'"))
  (check "unknown short option inside a bundle"
         (usage-failure-p (run "greet" "World" "-lz") "unknown option '-z'"))
  (check "--no- on a non-flag is unknown"
         (usage-failure-p (run "greet" "World" "--no-count") "unknown option '--no-count'"))

  ;; 10. Return values
  (let ((r (run "add-ints" "-7" "2")))
    (check "explicit (values exit-code value) kept"
           (and (eql (r-code r) 1) (eql (r-value r) -5))))
  (let ((r (run "just-number")))
    (check "single value -> (values 0 value)" (and (eql (r-code r) 0) (eql (r-value r) 42))))
  (let ((r (run "two-strings")))
    (check "non-integer first value -> exit 0, first value"
           (and (eql (r-code r) 0) (equal (r-value r) "a"))))
  (let ((r (run "early-exit")))
    (check "body runs to the end" (and (eql (r-code r) 0) (eq (r-value r) :ran))))
  (let ((r (run "early-exit" "--stop")))
    (check "return-from the command block"
           (and (eql (r-code r) 7) (eq (r-value r) :stopped))))
  (let ((r (run "warn-cmd")))
    (check "*error-output* bound to err-stream"
           (and (eql (r-code r) 1) (eq (r-value r) :warned)
                (string= (r-err r) (format nil "careful~%")) (string= (r-out r) ""))))
  (check "structured plist value returned"
         (equal (r-value (run "greet" "Ada" "Hey" "-c" "2" "--mode=json"))
                '(:name "Ada" :greeting "Hey" :loud nil :count 2 :mode "json")))
  (check "call-defcmd accepts a name"
         (equal (multiple-value-list
                 (call-defcmd "just-number" '()
                              :out-stream (make-broadcast-stream)
                              :err-stream (make-broadcast-stream)))
                '(0 42))))

(defun test-parsing-and-completions ()
  ;; 11. parse-defcmd-args directly
  (let ((e (find-defcmd "greet")))
    (check "parse -h -> :help" (eq (parse-defcmd-args e '("-h")) :help))
    (check "parse --help -> :help" (eq (parse-defcmd-args e '("World" "--help")) :help))
    (let ((alist (parse-defcmd-args e '("Bob" "-c" "2" "--loud"))))
      (check "alist positional" (equal (cdr (assoc 'name alist)) "Bob"))
      (check "alist positional default" (equal (cdr (assoc 'greeting alist)) "Hello"))
      (check "alist integer option" (eql (cdr (assoc 'count alist)) 2))
      (check "alist flag" (eq (cdr (assoc 'loud alist)) t))
      (check "alist option default" (equal (cdr (assoc 'mode alist)) "text")))
    (check "parse signals SIMPLE-ERROR on unknown option"
           (handler-case (progn (parse-defcmd-args e '("Bob" "--bogus")) nil)
             (simple-error (c) (contains (princ-to-string c) "unknown option '--bogus'"))))
    (check "parse signals SIMPLE-ERROR on missing argument"
           (handler-case (progn (parse-defcmd-args e '()) nil)
             (simple-error (c) (contains (princ-to-string c) "missing required argument NAME")))))
  (check "parse by name designator" (eq (parse-defcmd-args "greet" '("--help")) :help))
  (let ((alist (parse-defcmd-args "add-ints" '(1 2))))
    (check "non-string words are converted"
           (and (eql (cdr (assoc 'a alist)) 1) (eql (cdr (assoc 'b alist)) 2))))
  (check "parse accepts a vector argv"
         (equal (cdr (assoc 'files (parse-defcmd-args "cat-files" #("x" "y")))) '("x" "y")))

  ;; 12. Flag completions
  (check "completions for --"
         (equal (defcmd-flag-completions "greet" "--")
                '("--count" "--help" "--loud" "--mode" "--no-loud")))
  (check "completions for --no" (equal (defcmd-flag-completions "greet" "--no") '("--no-loud")))
  (check "completions for --c" (equal (defcmd-flag-completions "greet" "--c") '("--count")))
  (check "completions for -l" (equal (defcmd-flag-completions "greet" "-l") '("-l")))
  (let ((all (defcmd-flag-completions "greet" "-")))
    (check "completions include short options"
           (every (lambda (s) (member s all :test #'string=)) '("-c" "-h" "-l" "-m")))
    (check "completions are sorted" (sorted-p all))
    (check "empty prefix lists all 9" (= (length (defcmd-flag-completions "greet" "")) 9)))
  (check "completions for --no-c on default-T flag"
         (equal (defcmd-flag-completions "cat-files" "--no-c") '("--no-color")))
  (check "claimed -h listed once"
         (= 1 (count "-h" (defcmd-flag-completions "human" "-") :test #'string=)))
  (check "completions by symbol name" (equal (defcmd-flag-completions 'greet "--m") '("--mode")))
  (check "completions for unknown command -> NIL"
         (null (defcmd-flag-completions "no-such-defcmd-xyz" "--")))

  ;; 13. Redefinition & string names
  (defcmd temp-defcmd () 1)
  (defcmd temp-defcmd () (values 0 2))
  (check "redefinition replaces the entry" (eql (r-value (run "temp-defcmd")) 2))
  (remhash "temp-defcmd" *defcmds*)
  (check "remhash unregisters" (null (find-defcmd "temp-defcmd")))
  (defcmd "MixedCase" () :ok)
  (check "string names registered verbatim" (eq (r-value (run "MixedCase")) :ok))
  (check "string names are case-sensitive" (null (find-defcmd "mixedcase")))
  (remhash "MixedCase" *defcmds*)

  ;; 14. Bad DEFCMD forms fail at macroexpansion time
  (flet ((rejects-p (form)
           (handler-case (progn (macroexpand-1 form) nil)
             (error () t))))
    (check "valid form expands"
           (not (rejects-p '(defcmd ok-defcmd (x &rest r &key (y 1 :type :integer)) (list x r y)))))
    (check "invalid :type rejected" (rejects-p '(defcmd bad (&key (x nil :type :float)))))
    (check "variable bound twice rejected" (rejects-p '(defcmd bad (a &key a))))
    (check "--help option reserved" (rejects-p '(defcmd bad (&key (help nil :flag t)))))
    (check "duplicate short rejected"
           (rejects-p '(defcmd bad (&key (a nil :short #\x :flag t) (b nil :short #\x :flag t)))))
    (check "unknown option key rejected" (rejects-p '(defcmd bad (&key (x nil :bogus 1)))))
    (check "unknown positional key rejected" (rejects-p '(defcmd bad ((x :bogus 1)))))
    (check ":flag with :integer rejected" (rejects-p '(defcmd bad (&key (x nil :flag t :type :integer)))))
    (check "&optional unsupported" (rejects-p '(defcmd bad (&optional x))))
    (check "dangling &rest rejected" (rejects-p '(defcmd bad (&rest))))
    (check "two &rest variables rejected" (rejects-p '(defcmd bad (&rest a b))))
    (check "NIL command name rejected" (rejects-p '(defcmd nil ())))))

(defun run-defcmd-tests ()
  (setf *pass-count* 0 *fail-count* 0)
  (format t "~&=== glish defcmd Tests ===~%")
  (install-test-commands)
  (test-positionals)
  (test-option-values)
  (test-help-and-results)
  (test-parsing-and-completions)
  (format t "defcmd tests: ~D passed, ~D failed~%" *pass-count* *fail-count*)
  (zerop *fail-count*))

(unless (member :glish-running-master-suite *features*)
  (unless (run-defcmd-tests)
    (sb-ext:exit :code 1)))
