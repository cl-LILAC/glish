;;;; test-perf.lisp — Performance & scaling regression tests (Wave 4)

(in-package #:cl-user)

(defpackage #:glish.test-perf
  (:use #:cl #:glish.env #:glish.eval #:glish.builtins #:glish.history #:glish.complete #:glish.editor)
  (:export #:run-perf-tests))

(in-package #:glish.test-perf)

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

(defun elapsed-ms (t0)
  (truncate (* 1000 (- (get-internal-real-time) t0))
            internal-time-units-per-second))

(defun eval-capture (cmd &optional (state (make-shell-state)))
  (let ((out (make-string-output-stream))
        (err (make-string-output-stream)))
    (let ((*pipe-output-stream* out)
          (*pipe-error-stream* err))
      (let ((rc (handler-case
                    (eval-string cmd state)
                  (shell-exit-signal (sig) (shell-exit-signal-code sig)))))
        (values rc
                (get-output-stream-string out)
                (get-output-stream-string err))))))

(defun write-executable-script (path)
  (with-open-file (f path :direction :output :if-exists :supersede :if-does-not-exist :create)
    (format f "#!/bin/sh~%echo ok~%"))
  (sb-posix:chmod path #o755))

(defun run-perf-tests ()
  (setf *pass-count* 0 *fail-count* 0)
  (glish.posix:load-posix-shim)
  (format t "~&=== glish Performance & Scaling Regression Tests ===~%")

  ;; 1. $PATH command cache hit, invalidation on $PATH change, completion, and rehash
  (let* ((tmp-root (format nil "/tmp/glish-test-perf-~D" (glish.posix:get-pid)))
         (dir-a (concatenate 'string tmp-root "/binA"))
         (dir-b (concatenate 'string tmp-root "/binB"))
         (cmd-a (concatenate 'string dir-a "/glish_perf_cmd_a"))
         (cmd-b (concatenate 'string dir-b "/glish_perf_cmd_b"))
         (st (make-shell-state)))
    (unwind-protect
         (progn
           (ensure-directories-exist (concatenate 'string dir-a "/"))
           (ensure-directories-exist (concatenate 'string dir-b "/"))
           (write-executable-script cmd-a)
           (write-executable-script cmd-b)
           (invalidate-path-cache)
           (set-shell-var st "PATH" dir-a :export-p t)
           (let ((before *path-cache-rebuilds*))
             (check "$PATH cache resolves executable in dirA"
                    (string= (find-in-path "glish_perf_cmd_a" st) cmd-a))
             (check "$PATH cache rebuilt once on cold lookup"
                    (= *path-cache-rebuilds* (1+ before)))
             ;; Repeated keystroke highlight & completion lookups must reuse cache (0 rebuilds)
             (dotimes (k 50)
               (command-in-path-p "glish_perf_cmd_a" st)
               (command-in-path-p "glish_perf_nonexistent" st)
               (highlight-spans "glish_perf_cmd_a arg1" st))
             (let ((comp (complete-input "glish_perf_cmd_" 15 st)))
               (check "Tab completion uses $PATH cache and finds glish_perf_cmd_a"
                      (and (eq (completion-kind comp) :command)
                           (equal (completion-candidates comp) '("glish_perf_cmd_a")))))
             (check "50 highlight calls + Tab completion triggered 0 extra $PATH rebuilds"
                    (= *path-cache-rebuilds* (1+ before)))
             ;; Changing $PATH invalidates immediately
             (set-shell-var st "PATH" dir-b :export-p t)
             (check "$PATH change immediately resolves dirB executable"
                    (and (command-in-path-p "glish_perf_cmd_b" st)
                         (not (command-in-path-p "glish_perf_cmd_a" st))))
             (check "$PATH change triggered exactly 1 rebuild"
                    (= *path-cache-rebuilds* (+ before 2)))
             ;; Explicit rehash builtin forces rebuild
             (multiple-value-bind (rc out err) (eval-capture "rehash" st)
               (declare (ignore out err))
               (check "rehash builtin exits 0 and rebuilds $PATH cache"
                      (and (= rc 0) (= *path-cache-rebuilds* (+ before 3)))))))
      (invalidate-path-cache)
      (ignore-errors
        (let ((pid (glish.posix:spawn-process (list "/bin/rm" "-rf" tmp-root) :search-path-p nil)))
          (glish.posix:wait-pid pid)))))

  ;; 2. Iterative glob-match-p (anti-exponential backtracking + full glob semantics + strip-prefix/suffix)
  (let* ((evil-pat "*a*a*a*a*a*a*a*a*a*a*b")
         (non-match (make-string 60 :initial-element #\a))
         (do-match (concatenate 'string non-match "b"))
         (t0 (get-internal-real-time))
         (res-no (glob-match-p evil-pat non-match))
         (res-yes (glob-match-p evil-pat do-match))
         (ms (elapsed-ms t0)))
    (check "pathological multi-star glob non-match returns NIL" (null res-no))
    (check "pathological multi-star glob match returns T" (not (null res-yes)))
    (check "pathological multi-star glob finishes in < 200ms (non-exponential)" (< ms 200)))
  (check "glob ? single-char wildcard" (and (glob-match-p "a?c" "abc") (not (glob-match-p "a?c" "ac"))))
  (check "glob character class [a-z] and negation [!0-9]"
         (and (glob-match-p "[a-z][!0-9]*" "ax123")
              (not (glob-match-p "[a-z][!0-9]*" "a5123"))
              (glob-match-p "[^0-9]" "z")
              (not (glob-match-p "[^0-9]" "7"))))
  (check "glob literal ] first in class and unclosed ["
         (and (glob-match-p "[]a]" "]")
              (glob-match-p "a[b" "a[b")
              (not (glob-match-p "a[b" "axb"))))
  (check "glob backslash escapes"
         (and (glob-match-p "a\\*b\\?c" "a*b?c")
              (not (glob-match-p "a\\*b\\?c" "axbyc"))))
  (multiple-value-bind (rc out)
      (eval-capture "P=/usr/local/bin/glish; echo \"${P#*/}|${P##*/}|${P%/*}|${P%%/*}\"")
    (check "non-allocating strip-prefix/suffix glob preserves exact Bash results"
           (and (= rc 0)
                (string= out (format nil "usr/local/bin/glish|glish|/usr/local/bin|~%")))))

  ;; 3. O(N) dedup-strings order, uniqueness, and scaling
  (check "dedup-strings preserves first-seen order and removes duplicates"
         (equal (dedup-strings '("b" "a" "b" "c" "a" "d" "c"))
                '("b" "a" "c" "d")))
  (let* ((big (loop for i from 0 below 5000
                    collect (format nil "item-~D" (mod i 1000))))
         (t0 (get-internal-real-time))
         (uniq (dedup-strings big))
         (ms (elapsed-ms t0)))
    (check "dedup-strings handles 5000 items -> 1000 unique in < 200ms"
           (and (= (length uniq) 1000)
                (string= (first uniq) "item-0")
                (string= (car (last uniq)) "item-999")
                (< ms 200))))

  ;; 4. History cap enforcement in-session, case-insensitive substring search, & suggestion caching
  (let ((hist (make-history-store :file-path nil :max-entries 20)))
    (loop for i from 0 below 50
          do (append-history hist (format nil "cmd-~D" i) :cwd "/tmp" :rc 0))
    (check "append-history enforces max-entries cap in-memory"
           (= (length (history-entries hist)) 20))
    (check "append-history evicts oldest and retains newest entries"
           (and (string= (history-entry-cmd (aref (history-entries hist) 0)) "cmd-30")
                (string= (history-entry-cmd (aref (history-entries hist) 19)) "cmd-49")))
    (check "history-store-revision tracks monotonic updates even at cap"
           (= (history-store-revision hist) 50))
    ;; Case-insensitive substring search without downcasing copies
    (multiple-value-bind (e0 idx0) (search-history-substring hist "CMD-4" :skip 0)
      (declare (ignore idx0))
      (multiple-value-bind (e1 idx1) (search-history-substring hist "CMD-4" :skip 1)
        (declare (ignore idx1))
        (check "search-history-substring matches case-insensitively with skip"
               (and e0 (string= (history-entry-cmd e0) "cmd-49")
                    e1 (string= (history-entry-cmd e1) "cmd-48")))))
    ;; Duplicate-skipping in search-history-substring
    (let ((hdup (make-history-store :file-path nil :max-entries 20)))
      (append-history hdup "Echo Alpha" :cwd "/tmp" :rc 0)
      (append-history hdup "Echo Beta" :cwd "/tmp" :rc 0)
      (append-history hdup "Echo Alpha" :cwd "/tmp" :rc 0)
      (multiple-value-bind (m0 i0) (search-history-substring hdup "echo" :skip 0)
        (declare (ignore i0))
        (multiple-value-bind (m1 i1) (search-history-substring hdup "echo" :skip 1)
          (declare (ignore i1))
          (check "search-history-substring skips duplicate commands on skip > 0"
                 (and m0 (string= (history-entry-cmd m0) "Echo Alpha")
                      m1 (string= (history-entry-cmd m1) "Echo Beta"))))))
    ;; Editor suggestion cache hits across cursor movement and invalidates on new history even at cap
    (let ((ed (make-editor-state :history hist :shell-state (make-shell-state))))
      (loop for ch across "cmd-4" do (editor-handle-key ed (list :char ch)))
      (check "editor-suggestion returns latest matching suffix"
             (string= (editor-suggestion ed) "9"))
      (editor-handle-key ed '(:left))
      (check "editor-suggestion returns NIL when cursor is not at EOL"
             (null (editor-suggestion ed)))
      (editor-handle-key ed '(:right))
      (check "editor-suggestion reuses cached suggestion after cursor returns to EOL"
             (string= (editor-suggestion ed) "9"))
      ;; Appending at cap keeps length=20 but increments revision -> cache invalidates cleanly
      (append-history hist "cmd-499" :cwd "/tmp" :rc 0)
      (check "editor-suggestion invalidates when history updates at cap"
             (string= (editor-suggestion ed) "99"))))

  ;; 5. Streaming hybrid pipelines (infinite/large producer + early-closing consumer)
  (let ((t0 (get-internal-real-time)))
    (multiple-value-bind (rc out) (eval-capture "yes | true")
      (check "hybrid streaming: yes | true finishes promptly with rc=0"
             (and (= rc 0) (string= out "") (< (elapsed-ms t0) 3000)))))

  (let ((t0 (get-internal-real-time)))
    (multiple-value-bind (rc out) (eval-capture "true | yes | head -n 5")
      (check "hybrid streaming: true | yes | head -n 5 streams cleanly"
             (and (= rc 0)
                  (string= out (format nil "y~%y~%y~%y~%y~%"))
                  (< (elapsed-ms t0) 3000)))))

  (let ((t0 (get-internal-real-time)))
    (multiple-value-bind (rc out) (eval-capture "yes | ,(read-line *pipe-input*)")
      (check "hybrid streaming: yes | ,(read-line *pipe-input*) closes pipe & stops yes promptly"
             (and (= rc 0)
                  (string= out (format nil "y~%"))
                  (< (elapsed-ms t0) 3000)))))

  (let ((t0 (get-internal-real-time)))
    (multiple-value-bind (rc out)
        (eval-capture ",(loop repeat 100000 do (write-line \"streamline\")) | head -n 3")
      (check "hybrid streaming: Lisp producer | head -n 3 handles EPIPE cleanly"
             (and (= rc 0)
                  (string= out (format nil "streamline~%streamline~%streamline~%"))
                  (< (elapsed-ms t0) 3000)))))

  ;; Verify Lisp-object pipeline still passes live objects with zero serialization
  (multiple-value-bind (rc out)
      (eval-capture ",(list (cons :x 10) (cons :y 20)) | ,(mapcar #'cdr *pipe-input*) | ,(reduce #'+ *pipe-input*)")
    (check "hybrid Lisp -> Lisp live object passing preserved"
           (and (= rc 0) (string= out (format nil "30~%")))))

  ;; 6. Contiguous argv/env marshaling in spawn-process + incremental stdin scanner + Enter AST cache
  (let* ((many-env (append (list "PATH=/usr/bin:/bin" "GLISH_UTF8=λ-hello" "GLISH_EMPTY=")
                           (loop for i from 0 below 120
                                 collect (format nil "GLISH_PERF_VAR_~D=val_~D" i i))))
         (argv (list "/bin/sh" "-c"
                     "printf '%s|%s|%s|%s|%s' \"$1\" \"$2\" \"$GLISH_UTF8\" \"$GLISH_EMPTY\" \"$GLISH_PERF_VAR_119\""
                     "--" "arg-one" "λ-arg-two")))
    (multiple-value-bind (rfd wfd) (glish.posix:make-pipe :cloexec-p t)
      (let ((pid (glish.posix:spawn-process argv
                                            :env many-env
                                            :fd-actions (list (list :dup2 wfd 1))
                                            :search-path-p nil)))
        (glish.posix:fd-close wfd)
        (let ((out (glish.posix:fd-read-all-string rfd))
              (wr (glish.posix:wait-pid pid)))
          (glish.posix:fd-close rfd)
          (check "contiguous spawn-process marshals 120+ env vars and UTF-8 argv accurately"
                 (and (= (glish.posix:wait-result-code wr) 0)
                      (string= out "arg-one|λ-arg-two|λ-hello||val_119")))))))

  ;; Incremental non-interactive stdin scanner
  (let ((sc (glish::make-stdin-scan-state)))
    (glish::scan-stdin-line sc ",(progn")
    (check "stdin scanner marks unclosed Lisp form incomplete" (not (glish::stdin-scan-balanced-p sc)))
    (glish::scan-stdin-line sc "  (+ 1 2) ; ) in comment")
    (check "stdin scanner ignores ) inside Lisp ; comment" (not (glish::stdin-scan-balanced-p sc)))
    (glish::scan-stdin-line sc "  )")
    (check "stdin scanner marks closed Lisp form balanced" (glish::stdin-scan-balanced-p sc)))

  (let ((sc (glish::make-stdin-scan-state)))
    (glish::scan-stdin-line sc "cat <<'EOF'")
    (check "stdin scanner tracks open heredoc" (not (glish::stdin-scan-balanced-p sc)))
    (glish::scan-stdin-line sc "unclosed \" quote and ( paren inside heredoc")
    (check "stdin scanner ignores syntax inside heredoc body" (not (glish::stdin-scan-balanced-p sc)))
    (glish::scan-stdin-line sc "EOF")
    (check "stdin scanner closes heredoc on matching delimiter" (glish::stdin-scan-balanced-p sc)))

  (let ((sc (glish::make-stdin-scan-state)))
    (glish::scan-stdin-line sc "case x in a) echo $((1 << 4));; esac")
    (check "stdin scanner handles case ')' and arithmetic '<<' without false incomplete"
           (glish::stdin-scan-balanced-p sc)))

  ;; Pre-parsed AST cached on Enter (eliminates double-parse on interactive submit)
  (let ((ed (make-editor-state :shell-state (make-shell-state))))
    (loop for ch across "echo cached-ast" do (editor-handle-key ed (list :char ch)))
    (editor-handle-key ed '(:enter))
    (check "interactive Enter caches parsed AST on editor-state"
           (and (editor-done-p ed)
                (not (null (glish.editor::editor-state-parsed-ast ed)))
                (string= (glish.editor::editor-state-parsed-text ed) "echo cached-ast"))))

  (format t "Perf & Scaling tests: ~D passed, ~D failed~%" *pass-count* *fail-count*)
  (zerop *fail-count*))

(unless (member :glish-running-master-suite *features*)
  (unless (run-perf-tests)
    (sb-ext:exit :code 1)))
