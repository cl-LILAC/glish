;;;; package.lisp — Shared package & API contracts for glish

(defpackage #:glish.posix
  (:use #:cl)
  (:export
   ;; Library loader
   #:*shim-loaded-p*
   #:load-posix-shim
   ;; Conditions
   #:posix-error
   #:posix-error-errno
   #:posix-error-op
   #:posix-error-message
   ;; Process spawn & wait
   #:spawn-process
   #:wait-result
   #:make-wait-result
   #:wait-result-p
   #:wait-result-pid
   #:wait-result-kind
   #:wait-result-code
   #:wait-pid
   ;; File descriptors & pipes
   #:make-pipe
   #:fd-open
   #:fd-close
   #:fd-dup
   #:fd-dup2
   #:fd-read-bytes
   #:fd-write-bytes
   #:fd-read-all-string
   #:fd-write-all-string
   ;; Process groups, signals & TTY
   #:get-pid
   #:get-pgrp
   #:set-pgid
   #:tc-get-pgrp
   #:tc-set-pgrp
   #:send-signal
   #:isa-tty-p
   #:tty-size
   #:tty-raw-enter
   #:tty-raw-leave
   #:signals-init
   #:setup-interactive-signals
   #:signal-fd
   #:signal-drain
   #:poll-fds
   #:regex-match-p
   ;; Working directory & environment
   #:shell-chdir
   #:shell-getcwd
   #:shell-getenv
   #:shell-setenv
   #:shell-unsetenv
   #:shell-environ
   ;; Signal constants
   #:+sighup+
   #:+sigint+
   #:+sigquit+
   #:+sigkill+
   #:+sigpipe+
   #:+sigterm+
   #:+sigchld+
   #:+sigcont+
   #:+sigtstp+
   #:+sigwinch+))

(defpackage #:glish.ast
  (:use #:cl)
  (:export
   ;; Conditions
   #:glish-parse-error
   #:parse-error-message
   #:parse-error-position
   #:parse-error-line
   #:parse-error-column
   #:incomplete-input-error
   #:incomplete-input-reason
   ;; Word & word parts
   #:word-node
   #:make-word-node
   #:word-node-p
   #:word-parts
   #:literal-part
   #:make-literal-part
   #:literal-part-p
   #:part-text
   #:single-quoted-part
   #:make-single-quoted-part
   #:single-quoted-part-p
   #:double-quoted-part
   #:make-double-quoted-part
   #:double-quoted-part-p
   #:part-parts
   #:ansi-c-quoted-part
   #:make-ansi-c-quoted-part
   #:ansi-c-quoted-part-p
   #:var-ref-part
   #:make-var-ref-part
   #:var-ref-part-p
   #:var-name
   #:var-op
   #:var-arg
   #:cmd-subst-part
   #:make-cmd-subst-part
   #:cmd-subst-part-p
   #:cmd-subst-ast
   #:lisp-eval-part
   #:make-lisp-eval-part
   #:lisp-eval-part-p
   #:lisp-source
   #:lisp-splice-part
   #:make-lisp-splice-part
   #:lisp-splice-part-p
   #:arith-part
   #:make-arith-part
   #:arith-part-p
   #:arith-source
   #:proc-subst-part
   #:make-proc-subst-part
   #:proc-subst-part-p
   #:proc-subst-dir
   #:proc-subst-ast
   #:ext-test-node
   #:make-ext-test-node
   #:ext-test-node-p
   #:ext-test-tokens
   #:ext-test-redirects
   ;; Redirections & assignments
   #:redirect-node
   #:make-redirect-node
   #:redirect-node-p
   #:redirect-fd
   #:redirect-op
   #:redirect-target
   #:assignment-node
   #:make-assignment-node
   #:assignment-node-p
   #:assignment-name
   #:assignment-value
   ;; Statements & commands
   #:simple-command-node
   #:make-simple-command-node
   #:simple-command-node-p
   #:cmd-assignments
   #:cmd-words
   #:cmd-redirects
   #:lisp-statement-node
   #:make-lisp-statement-node
   #:lisp-statement-node-p
   #:lisp-redirects
   #:pipeline-node
   #:make-pipeline-node
   #:pipeline-node-p
   #:pipeline-commands
   #:pipeline-negated-p
   #:and-or-node
   #:make-and-or-node
   #:and-or-node-p
   #:and-or-op
   #:and-or-left
   #:and-or-right
   #:list-node
   #:make-list-node
   #:list-node-p
   #:list-items
   #:subshell-node
   #:make-subshell-node
   #:subshell-node-p
   #:subshell-body
   #:subshell-redirects
   #:brace-group-node
   #:make-brace-group-node
   #:brace-group-node-p
   #:brace-body
   #:brace-redirects
   #:if-node
   #:make-if-node
   #:if-node-p
   #:if-clauses
   #:if-else
   #:if-redirects
   #:for-node
   #:make-for-node
   #:for-node-p
   #:for-var
   #:for-words
   #:for-body
   #:for-redirects
   #:while-node
   #:make-while-node
   #:while-node-p
   #:while-cond
   #:while-body
   #:while-until-p
   #:while-redirects
   #:case-node
   #:make-case-node
   #:case-node-p
   #:case-word
   #:case-items
   #:case-redirects
   #:function-def-node
   #:make-function-def-node
   #:function-def-node-p
   #:func-name
   #:func-body
   #:func-redirects))

(defpackage #:glish.parser
  (:use #:cl #:glish.ast)
  (:export
   #:token
   #:make-token
   #:token-p
   #:token-type
   #:token-value
   #:token-position
   #:token-line
   #:token-column
   #:tokenize
   #:parse-input))

(defpackage #:glish.env
  (:use #:cl)
  (:export
   #:shell-state
   #:make-shell-state
   #:clone-shell-state
   #:*shell*
   #:shell-cwd
   #:shell-last-status
   #:shell-last-bg-pid
   #:shell-positional-params
   #:shell-script-name
   #:shell-aliases
   #:shell-functions
   #:shell-options
   #:shell-exit-requested-p
   #:shell-exit-code
   #:shell-var
   #:set-shell-var
   #:unset-shell-var
   #:export-shell-var
   #:local-shell-var
   #:push-local-scope
   #:pop-local-scope
   #:exported-env-list
   #:shell-alias
   #:set-shell-alias
   #:unset-shell-alias
   #:shell-function
   #:set-shell-function
   #:unset-shell-function
   #:sync-cwd-from-os))

(defpackage #:glish.eval
  (:use #:cl #:glish.ast #:glish.env)
  (:export
   #:*pipe-input*
   #:*pipe-output-stream*
   #:*pipe-error-stream*
   #:shell-exit-signal
   #:shell-exit-signal-code
   #:shell-return-signal
   #:shell-return-signal-code
   #:shell-break-signal
   #:shell-break-signal-levels
   #:shell-continue-signal
   #:shell-continue-signal-levels
   #:write-for-pipe
   #:dedup-strings
   #:expand-word
   #:expand-words
   #:glob-match-p
   #:eval-ast
   #:eval-string
   #:eval-lisp-source))

(defpackage #:glish.builtins
  (:use #:cl #:glish.env)
  (:export
   #:*builtins*
   #:find-builtin
   #:define-builtin
   #:builtin-names
   #:*path-cache-rebuilds*
   #:invalidate-path-cache
   #:find-in-path
   #:command-in-path-p
   #:path-command-names
   ;; Lisp-friendly pipeline helpers re-exported to glish & glish-user
   #:lines
   #:slurp
   #:files
   #:where
   #:select-fields
   #:env-alist
   #:pwd-path))

(defpackage #:glish.jobs
  (:use #:cl)
  (:export
   #:*interactive-p*
   #:*shell-pgid*
   #:*tty-fd*
   #:job
   #:make-job
   #:job-p
   #:job-id
   #:job-pgid
   #:job-pids
   #:job-command
   #:job-status
   #:job-exit-code
   #:job-notified-p
   #:init-interactive-job-control
   #:list-jobs
   #:find-job
   #:register-job
   #:remove-job
   #:reap-jobs
   #:notify-completed-jobs
   #:wait-for-foreground-job
   #:continue-job-foreground
   #:continue-job-background
   #:wait-for-job-spec
   #:kill-job-spec))

(defpackage #:glish.history
  (:use #:cl)
  (:export
   #:history-entry
   #:make-history-entry
   #:history-entry-ts
   #:history-entry-cwd
   #:history-entry-rc
   #:history-entry-cmd
   #:history-store
   #:make-history-store
   #:history-store-max-entries
   #:history-store-revision
   #:history-entries
   #:history-file-path
   #:default-history-path
   #:load-history
   #:append-history
   #:search-history-prefix
   #:search-history-substring
   #:recent-history))

(defpackage #:glish.complete
  (:use #:cl)
  (:export
   #:candidate
   #:candidate-text
   #:candidate-kind
   #:candidate-signature
   #:candidate-summary
   #:candidate-source
   #:candidate-options
   #:candidate-subcommands
   #:completion-items
   #:completion-result
   #:make-completion-result
   #:completion-start
   #:completion-end
   #:completion-candidates
   #:completion-common-prefix
   #:completion-kind
   #:complete-input))

(defpackage #:glish.editor
  (:use #:cl)
  (:export
   #:*editor-mode*
   #:*prompt-fn*
   #:*emit-osc-p*
   #:editor-state
   #:make-editor-state
   #:editor-text
   #:editor-cursor
   #:editor-mode
   #:editor-vi-state
   #:editor-lisp-mode-p
   #:editor-kill-ring
   #:editor-history
   #:editor-search-mode-p
   #:editor-search-query
   #:editor-completions
   #:editor-done-p
   #:editor-result
   #:editor-eof-p
   #:editor-aborted-p
   #:decode-key-bytes
   #:editor-handle-key
   #:editor-suggestion
   #:highlight-spans
   #:find-matching-paren
   #:render-editor-frame
   #:read-interactive-line))

(defpackage #:glish.prompt
  (:use #:cl)
  (:export
   #:*prompt-theme*
   #:*prompt-segments*
   #:*rprompt-segments*
   #:*last-command-duration-ms*
   #:*use-ps1-fallback-p*
   #:define-prompt-segment
   #:use-prompt-theme
   #:available-prompt-themes
   #:render-ps1
   #:render-prompt
   #:render-rprompt))

(defpackage #:glish.data
  (:use #:cl)
  (:export
   #:*pretty-tables-p*
   #:os-process
   #:proc-pid
   #:proc-name
   #:proc-state
   #:proc-rss-mb
   #:proc-cmdline
   #:file-entry
   #:file-name
   #:file-kind
   #:file-size
   #:file-mode
   #:file-mtime
   #:tabular-object-p
   #:object-columns
   #:format-table
   #:ps
   #:ls*
   #:from-json
   #:to-json
   #:sort-by
   #:group-by
   #:take))

(defpackage #:glish.defcmd
  (:use #:cl)
  (:export
   #:*defcmds*
   #:defcmd-entry
   #:defcmd-entry-source
   #:defcmd-entry-name
   #:defcmd-entry-doc
   #:defcmd-entry-positionals
   #:defcmd-entry-options
   #:defcmd-entry-fn
   #:defcmd
   #:find-defcmd
   #:defcmd-names
   #:format-defcmd-help
   #:parse-defcmd-args
   #:call-defcmd
   #:defcmd-flag-completions))

(defpackage #:glish.restarts
  (:use #:cl)
  (:export
   #:*interactive-restarts-p*
   #:*restart-reader-fn*
   #:*restart-output-stream*
   #:glish-shell-error
   #:glish-command-not-found
   #:command-not-found-name
   #:glish-path-not-found
   #:path-not-found-path
   #:glish-permission-denied
   #:permission-denied-path
   #:permission-denied-op
   #:abort-command
   #:retry-command
   #:skip-item
   #:prompt-and-invoke-restart
   #:with-shell-restarts
   #:map-with-restarts))

(defpackage #:glish
  (:use #:cl)
  (:import-from #:glish.eval
                #:*pipe-input*
                #:write-for-pipe
                #:eval-string
                #:eval-ast)
  (:import-from #:glish.builtins
                #:lines
                #:slurp
                #:files
                #:where
                #:select-fields
                #:env-alist
                #:pwd-path)
  (:import-from #:glish.prompt
                #:*prompt-theme*
                #:*prompt-segments*
                #:*rprompt-segments*
                #:define-prompt-segment
                #:use-prompt-theme
                #:available-prompt-themes)
  (:import-from #:glish.data
                #:*pretty-tables-p*
                #:os-process
                #:proc-pid
                #:proc-name
                #:proc-state
                #:proc-rss-mb
                #:proc-cmdline
                #:file-entry
                #:file-name
                #:file-kind
                #:file-size
                #:file-mode
                #:file-mtime
                #:ps
                #:ls*
                #:from-json
                #:to-json
                #:sort-by
                #:group-by
                #:take)
  (:import-from #:glish.defcmd
                #:defcmd
                #:find-defcmd
                #:defcmd-names)
  (:import-from #:glish.restarts
                #:*interactive-restarts-p*
                #:with-shell-restarts
                #:map-with-restarts
                #:abort-command
                #:retry-command
                #:skip-item)
  (:export
   #:+version+
   #:*pipe-input*
   #:write-for-pipe
   #:eval-string
   #:eval-ast
   #:lines
   #:slurp
   #:files
   #:where
   #:select-fields
   #:env-alist
   #:pwd-path
   #:*prompt-theme*
   #:*prompt-segments*
   #:*rprompt-segments*
   #:define-prompt-segment
   #:use-prompt-theme
   #:available-prompt-themes
   #:*pretty-tables-p*
   #:os-process
   #:proc-pid
   #:proc-name
   #:proc-state
   #:proc-rss-mb
   #:proc-cmdline
   #:file-entry
   #:file-name
   #:file-kind
   #:file-size
   #:file-mode
   #:file-mtime
   #:ps
   #:ls*
   #:from-json
   #:to-json
   #:sort-by
   #:group-by
   #:take
   #:defcmd
   #:find-defcmd
   #:defcmd-names
   #:*interactive-restarts-p*
   #:with-shell-restarts
   #:map-with-restarts
   #:abort-command
   #:retry-command
   #:skip-item
   #:glish-main))

(defpackage #:glish-user
  (:use #:cl #:glish))
