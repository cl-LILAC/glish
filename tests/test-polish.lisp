;;;; test-polish.lisp — Tests for prompt/powerline/PS1/RPROMPT, aliases, $(( )), braces, [[ ]], <( ), and structured data/tables

(in-package #:cl-user)

(defpackage #:glish.test-polish
  (:use #:cl #:glish.env #:glish.eval #:glish.prompt #:glish.data #:glish.editor)
  (:export #:run-polish-tests))

(in-package #:glish.test-polish)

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

(defun eval-capture (cmd &optional (state (make-shell-state)))
  (let ((out (make-string-output-stream))
        (err (make-string-output-stream)))
    (let ((*pipe-output-stream* out)
          (*pipe-error-stream* err))
      (let ((rc (eval-string cmd state)))
        (values rc (get-output-stream-string out) (get-output-stream-string err))))))

(defun run-bash-capture (cmd)
  (multiple-value-bind (rfd wfd) (glish.posix:make-pipe :cloexec-p t)
    (let ((pid nil) (out ""))
      (unwind-protect
           (progn
             (setf pid (glish.posix:spawn-process
                        (list "/bin/bash" "-c" cmd)
                        :fd-actions (list (list :dup2 wfd 1))
                        :search-path-p nil))
             (glish.posix:fd-close wfd)
             (setf wfd nil)
             (setf out (glish.posix:fd-read-all-string rfd))
             (glish.posix:fd-close rfd)
             (setf rfd nil))
        (when wfd (ignore-errors (glish.posix:fd-close wfd)))
        (when rfd (ignore-errors (glish.posix:fd-close rfd))))
      (let ((wr (glish.posix:wait-pid pid)))
        (values (glish.posix:wait-result-code wr) out)))))

(defun check-bash-parity (label cmd)
  (multiple-value-bind (grc gout gerr) (eval-capture cmd)
    (declare (ignore gerr))
    (multiple-value-bind (brc bout) (run-bash-capture cmd)
      (if (and (= grc brc) (string= gout bout))
          (incf *pass-count*)
          (progn
            (incf *fail-count*)
            (format *error-output*
                    "  PARITY FAIL (~A):~%    cmd:   ~S~%    glish: rc=~D out=~S~%    bash:  rc=~D out=~S~%"
                    label cmd grc gout brc bout))))))

(defun run-polish-tests ()
  (setf *pass-count* 0 *fail-count* 0)
  (glish.posix:load-posix-shim)
  (format t "~&=== glish Prompt, Polish & Structured Data Tests ===~%")

  ;; 1. Prompt engine: :lilac ligatures, :powerline, :minimal, custom segment, RPROMPT, PS1 fallback
  (let ((st (make-shell-state))
        (saved-theme *prompt-theme*)
        (saved-segs (copy-list *prompt-segments*))
        (saved-rsegs (copy-list *rprompt-segments*)))
    (unwind-protect
         (progn
           (unset-shell-var st "PS1")
           (use-prompt-theme :lilac)
           (let ((p-sh (render-prompt st :lisp-mode-p nil))
                 (p-cl (render-prompt st :lisp-mode-p t))
                 (rp   (render-rprompt st)))
             (check ":lilac shell prompt uses => ligature" (search "=>" p-sh))
             (check ":lilac Lisp prompt uses λ=> ligature" (search (format nil "~C=>" (code-char #x03BB)) p-cl))
             (check ":lilac RPROMPT contains clock/host/heap with :: separator"
                    (and (stringp rp) (search "::" rp) (search "M" rp))))
           (use-prompt-theme :powerline)
           (let ((pl (render-prompt st))
                 (rpl (render-rprompt st)))
             (check ":powerline left prompt uses U+E0B0 arrow" (find (code-char #xE0B0) pl))
             (check ":powerline right prompt uses U+E0B2 arrow" (find (code-char #xE0B2) rpl)))
           (use-prompt-theme :minimal)
           (check ":minimal prompt renders cleanly" (search "=>" (render-prompt st)))
           ;; Custom segment via define-prompt-segment
           (define-prompt-segment :test-tag (ctx)
             (declare (ignore ctx))
             (values "CUSTOM" "35" "45"))
           (let ((*prompt-segments* '(:test-tag :mode)))
             (check "custom segment appears in prompt" (search "CUSTOM" (render-prompt st))))
           ;; PS1 fallback
           (set-shell-var st "PS1" "\\u@\\h:\\W\\$ ")
           (let ((ps1-out (render-prompt st)))
             (check "PS1 fallback renders user@host:dir$"
                    (and (search "@" ps1-out) (search ":" ps1-out)
                         (or (search "$ " ps1-out) (search "# " ps1-out))))
             (check "PS1 fallback suppresses RPROMPT" (null (render-rprompt st))))
           ;; RPROMPT collision avoidance in render-editor-frame
           (let ((ed (make-editor-state :shell-state st)))
             (editor-handle-key ed '(:paste "echo hi"))
             (let ((wide (render-editor-frame ed "=> " 80 :rprompt-str "12:34 :: host"))
                   (narrow (render-editor-frame ed "=> " 18 :rprompt-str "12:34 :: host")))
               (check "RPROMPT rendered when terminal is wide" (search "12:34 :: host" wide))
               (check "RPROMPT hidden cleanly when line approaches right edge"
                      (not (search "12:34 :: host" narrow))))))
      (setf *prompt-theme* saved-theme
            *prompt-segments* saved-segs
            *rprompt-segments* saved-rsegs)))

  ;; 2. Live alias expansion (including cycle protection)
  (let ((st (make-shell-state)))
    (multiple-value-bind (rc out) (eval-capture "alias greet='echo hello'; greet glish" st)
      (check "live alias expands on command lookup"
             (and (= rc 0) (string= out (format nil "hello glish~%")))))
    (multiple-value-bind (rc out) (eval-capture "alias a='b'; alias b='echo safe'; a ok" st)
      (check "recursive alias chain expands"
             (and (= rc 0) (string= out (format nil "safe ok~%")))))
    ;; Cycle guard: should not infinite loop
    (eval-capture "alias loop1='loop2'; alias loop2='loop1'" st)
    (multiple-value-bind (rc out err) (eval-capture "loop1" st)
      (declare (ignore out err))
      (check "cyclic alias terminates cleanly with 127" (= rc 127))))

  ;; 3. Arithmetic expansion $(( ... )) — Bash parity
  (check-bash-parity "arith precedence" "echo $((1 + 2 * 3)) $(( (1 + 2) * 3 )) $((2 ** 8))")
  (check-bash-parity "arith var + assign" "x=10; echo $((x + 5)) $((x += 7)) $x $((x > 15 ? 100 : 200))")
  (check-bash-parity "arith hex & bitwise" "echo $((0x10 + 0x0f)) $((1 << 4)) $((15 & 6))")

  ;; 4. Brace expansion — Bash parity
  (check-bash-parity "brace comma list" "echo file_{a,b,c}.lisp")
  (check-bash-parity "brace int range" "echo {1..5} {5..1} {1..9..2}")
  (check-bash-parity "brace alpha range" "echo {a..e}")
  (check-bash-parity "brace nested" "echo pre_{a,{b,c}}_post")
  (check-bash-parity "quoted braces stay literal" "echo '{a,b}' \"{1..3}\"")

  ;; 5. Extended test [[ ... ]] — Bash parity + POSIX ERE =~
  (check-bash-parity "[[ glob == ]]" "[[ foo.lisp == *.lisp ]] && echo yes || echo no")
  (check-bash-parity "[[ regex =~ ]]" "[[ glish-0.2 =~ ^glish-[0-9]+\\.[0-9]+$ ]] && echo match || echo miss")
  (check-bash-parity "[[ && || ! ]]" "[[ ( -n hi && 5 -gt 3 ) && ! ( a == b ) ]] && echo ok || echo bad")
  (check-bash-parity "[[ -d /tmp ]]" "[[ -d /tmp && ! -z hello ]] && echo dir_ok")

  ;; 6. Process substitution <(cmd) — Bash parity
  (check-bash-parity "process subst cat <()" "/usr/bin/cat <(echo from_proc_subst)")
  (check-bash-parity "process subst diff <() <()" "/usr/bin/diff <(printf 'a\\nb\\n') <(printf 'a\\nb\\n') && echo same")

  ;; 7. Pretty TTY tables & structured data helpers (ps, ls*, from-json, to-json, sort-by, group-by, take)
  (let* ((rows (list (list :name "glish" :lang "CL" :lines 4000)
                     (list :name "side2" :lang "C++" :lines 12000)))
         (tbl (with-output-to-string (s) (format-table rows :stream s :ansi-p nil))))
    (check "tabular-object-p recognizes plist rows" (tabular-object-p rows))
    (check "format-table draws Unicode box borders and headers"
           (and (search "┌" tbl) (search "NAME" tbl) (search "glish" tbl) (search "12000" tbl) (search "┘" tbl))))

  (let ((procs (ps)))
    (check "ps returns non-empty list of os-process CLOS objects"
           (and (> (length procs) 0)
                (typep (first procs) 'os-process)
                (find (glish.posix:get-pid) procs :key #'proc-pid))))

  (let ((entries (ls* "/tmp")))
    (check "ls* returns list of file-entry CLOS objects"
           (or (null entries) (typep (first entries) 'file-entry))))

  (let* ((parsed (from-json "{\"name\":\"glish\",\"ver\":2,\"ok\":true,\"items\":[1,2,3]}"))
         (roundtrip (to-json parsed)))
    (check "from-json parses nested object/array/bool/int"
           (and (string= (cdr (assoc "name" parsed :test #'string=)) "glish")
                (= (cdr (assoc "ver" parsed :test #'string=)) 2)
                (eq (cdr (assoc "ok" parsed :test #'string=)) t)
                (equal (cdr (assoc "items" parsed :test #'string=)) '(1 2 3))))
    (check "to-json serializes object cleanly"
           (and (search "\"name\":\"glish\"" roundtrip)
                (search "[1,2,3]" roundtrip))))

  ;; Hybrid pipeline combining external JSON -> Lisp from-json -> sort-by -> take
  (multiple-value-bind (rc out)
      (eval-capture "/usr/bin/printf '[{\"k\":\"z\",\"n\":1},{\"k\":\"a\",\"n\":9},{\"k\":\"m\",\"n\":5}]' | λ(from-json) | λ(sort-by (lambda (r) (cdr (assoc \"n\" r :test #'string=))) :desc t) | λ(take 2) | λ(mapcar (lambda (r) (cdr (assoc \"k\" r :test #'string=))) *pipe-input*)")
    (check "hybrid JSON -> sort-by :desc -> take 2 pipeline"
           (and (= rc 0) (string= out (format nil "a~%m~%")))))

  (let ((grouped (group-by #'evenp '(1 2 3 4 5))))
    (check "group-by partitions into keyed buckets"
           (and (equal (cdr (assoc nil grouped)) '(1 3 5))
                (equal (cdr (assoc t grouped)) '(2 4)))))

  (format t "Polish & Data tests: ~D passed, ~D failed~%" *pass-count* *fail-count*)
  (zerop *fail-count*))

(unless (member :glish-running-master-suite *features*)
  (unless (run-polish-tests)
    (sb-ext:exit :code 1)))
