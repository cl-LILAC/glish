;;;; test-side2.lisp — Unit tests for optional glish/side2 read-only integration
;;;;
;;;; Uses cl-side2's deterministic mock-transport (zero live side2d daemon needed).
;;;; Gracefully skips if cl-side2 is not present next to glish.

(in-package #:cl-user)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (require :asdf))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (unless (find-package '#:glish.data)
    (let* ((here (or *compile-file-truename* *load-truename* *default-pathname-defaults*))
           (glish-root (make-pathname :name nil :type nil :defaults (merge-pathnames "../" here))))
      (asdf:load-asd (merge-pathnames "glish.asd" glish-root))
      (asdf:load-system "glish"))))

(defpackage #:glish.test-side2
  (:use #:cl)
  (:export #:run-side2-tests))

(in-package #:glish.test-side2)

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

(defun %try-load-glish-side2 ()
  "Locate sibling ../cl-side2/cl-side2.asd (if not already registered) and load glish/side2."
  (let* ((here (or *compile-file-truename* *load-truename* *default-pathname-defaults*))
         (glish-root (make-pathname :name nil :type nil :defaults (merge-pathnames "../" here)))
         (glish-asd (merge-pathnames "glish.asd" glish-root))
         (cl-side2-asd (merge-pathnames "../cl-side2/cl-side2.asd" glish-root)))
    (unless (asdf:find-system "glish" nil)
      (asdf:load-asd glish-asd))
    (unless (asdf:find-system "cl-side2" nil)
      (when (probe-file cl-side2-asd)
        (asdf:load-asd cl-side2-asd)))
    (when (asdf:find-system "cl-side2" nil)
      (asdf:load-system "glish/side2")
      t)))

(defun run-side2-tests ()
  (setf *pass-count* 0 *fail-count* 0)
  (unless (%try-load-glish-side2)
    (format t "~&[test-side2] cl-side2 not found; skipping optional glish/side2 tests.~%")
    (return-from run-side2-tests t))
  (let* ((pkg (find-package '#:glish.side2))
         (s2 (find-package '#:cl-side2))
         (sym-client (find-symbol "*SIDE2-CLIENT*" pkg))
         (fn-status (find-symbol "SIDE2-STATUS" pkg))
         (fn-spaces (find-symbol "SIDE2-SPACES" pkg))
         (fn-sessions (find-symbol "SIDE2-SESSIONS" pkg))
         (fn-read (find-symbol "SIDE2-READ" pkg))
         (fn-disconnect (find-symbol "DISCONNECT-SIDE2" pkg))
         ;; Build deterministic mock transport + client
         (tr (funcall (find-symbol "MAKE-MOCK-TRANSPORT" s2)
                      :subprotocol (symbol-value (find-symbol "+WS-SUBPROTOCOL-V2+" s2))))
         (client (funcall (find-symbol "MAKE-CLIENT" s2) :transport tr :protocol :v2))
         (jhash (find-symbol "JHASH" s2))
         (jstr (find-symbol "JSON-STRINGIFY" s2)))
    ;; Browse the real optional system with no client connected.
    (flet ((item (input text)
             (find text (glish.complete:completion-items
                         (glish.complete:complete-input input (length input) nil))
                   :key #'glish.complete:candidate-text :test #'equal)))
      (let ((cmd (item "side2-se" "side2-sessions"))
            (opt (item "side2-read --li" "--lines"))
            (fn (item "λ(glish.side2:side2-r" "glish.side2:side2-read")))
        (check "SIDE2 command metadata"
               (and (eq :side2 (glish.complete:candidate-kind cmd))
                    (search "SIDE2 sessions" (glish.complete:candidate-summary cmd))
                    (member "--attention" (glish.complete:candidate-options cmd) :test #'equal)))
        (check "SIDE2 flag metadata"
               (and (eq :option (glish.complete:candidate-kind opt))
                    (search "-n" (glish.complete:candidate-signature opt))
                    (search "last N" (glish.complete:candidate-summary opt))))
        (check "SIDE2 Lisp interface"
               (and (search "session-id" (glish.complete:candidate-signature fn))
                    (search "visible grid" (glish.complete:candidate-summary fn))))
        (check "cl-side2 exports discoverable by operation"
               (item ",(fleet-list-sess" "cl-side2:fleet-list-sessions"))
        (check "no implicit client connection" (null (symbol-value sym-client)))))
    (funcall (find-symbol "CLIENT-CONNECT" s2) client)
    (funcall (find-symbol "CLIENT-POLL" s2) client 100)
    ;; Inject welcome + S2F2 grid frame + transcript entries
    (funcall (find-symbol "MOCK-TRANSPORT-INJECT-TEXT" s2)
             tr
             (funcall jstr
                      (funcall jhash
                               "type" "welcome"
                               "protocol" 2
                               "peer_id" "steam-machine1"
                               "daemon_id" "42"
                               "epoch" "3"
                               "cursor" "50"
                               "spaces" (vector (funcall jhash "space_id" "1" "name" "lilac" "cwd" "/home/swatson/Repos/lilac")
                                                (funcall jhash "space_id" "2" "name" "side2" "cwd" "/home/swatson/Repos/lilac/side2d"))
                               "tabs" (vector (funcall jhash "tab_id" "10" "space_id" "1" "title" "claude"
                                                       "panes" (vector (funcall jhash "kind" "terminal" "session_id" "101" "pane_name" "worker"))))
                               "terminals" (vector (funcall jhash "session_id" "101" "space_id" "1" "tab_id" "10"
                                                            "cols" 40 "rows" 6 "alive" :true "attention" :true "unread" :false
                                                            "agent" (funcall jhash "harness" "claude" "state" "working"))
                                                   (funcall jhash "session_id" "102" "space_id" "2"
                                                            "cols" 40 "rows" 6 "alive" :true "attention" :false "unread" :false
                                                            "agent" (funcall jhash "harness" "shell" "state" "idle")))
                               "questions" (vector))))
    (funcall (find-symbol "MOCK-TRANSPORT-INJECT-BINARY" s2)
             tr
             (funcall (find-symbol "ENCODE-S2F2-FRAME" s2)
                      :snapshot t :cols 40 :rows 6 :cursor-x 0 :cursor-y 1
                      :session-id 101 :generation 4
                      :dirty-rows (list (cons 0 (list (list :text "line-0: hello glish")))
                                        (cons 1 (list (list :text "line-1: all green"))))))
    (funcall (find-symbol "MOCK-TRANSPORT-INJECT-TEXT" s2)
             tr
             (funcall jstr
                      (funcall jhash "type" "event" "event" "transcript.entries" "epoch" "3" "cursor" "51"
                               "data" (funcall jhash "session_id" "101" "epoch" "1" "change_cursor" "10"
                                               "entries" (vector (funcall jhash "uid" "t1" "display_pos" 1 "rev" 1
                                                                          "role" "assistant" "status" "complete" "text" "Ready"))))))
    (funcall (find-symbol "CLIENT-POLL" s2) client 110)

    ;; Bind *side2-client* dynamically and test both Lisp API and DEFCMD shell commands
    (progv (list sym-client) (list client)
      (let ((st (funcall fn-status)))
        (check "side2-status connected" (eq t (getf st :connected)))
        (check "side2-status peer-id" (string= "steam-machine1" (getf st :peer-id)))
        (check "side2-status spaces count" (= 2 (getf st :spaces)))
        (check "side2-status sessions count" (= 2 (getf st :sessions))))

      (let ((spaces (funcall fn-spaces)))
        (check "side2-spaces count" (= 2 (length spaces)))
        (check "side2-spaces object-columns" (consp (glish.data:object-columns (first spaces)))))

      (let ((all-sess (funcall fn-sessions))
            (claude-sess (funcall fn-sessions :harness "claude"))
            (attn-sess (funcall fn-sessions :attention-only t)))
        (check "side2-sessions all" (= 2 (length all-sess)))
        (check "side2-sessions harness filter" (= 1 (length claude-sess)))
        (check "side2-sessions attention filter" (= 1 (length attn-sess)))
        (check "side2-sessions object-columns" (consp (glish.data:object-columns (first all-sess)))))

      (let ((screen (funcall fn-read 101))
            (tail1  (funcall fn-read 101 :lines 1))
            (tx     (funcall fn-read 101 :transcript-p t)))
        (check "side2-read screen text" (and (search "line-0: hello glish" screen)
                                             (search "line-1: all green" screen) t))
        (check "side2-read lines limit" (string= "line-1: all green" tail1))
        (check "side2-read transcript entries" (= 1 (length tx))))

      ;; Verify DEFCMD shell commands execute cleanly and remain strictly read-only
      (check "defcmd side2-status registered" (not (null (glish.defcmd:find-defcmd "side2-status"))))
      (check "defcmd side2-spaces registered" (not (null (glish.defcmd:find-defcmd "side2-spaces"))))
      (check "defcmd side2-sessions registered" (not (null (glish.defcmd:find-defcmd "side2-sessions"))))
      (check "defcmd side2-read registered" (not (null (glish.defcmd:find-defcmd "side2-read"))))
      (multiple-value-bind (rc val)
          (glish.defcmd:call-defcmd (glish.defcmd:find-defcmd "side2-read") '("101" "-n" "1"))
        (check "defcmd side2-read exit 0" (= 0 rc))
        (check "defcmd side2-read output" (string= "line-1: all green" val)))
      (check "strictly read-only: zero outbound messages sent"
             (null (funcall (find-symbol "MOCK-TRANSPORT-SENT-MESSAGES" s2) tr)))

      (funcall fn-disconnect client)))

  (format t "~&[test-side2] ~D passed, ~D failed~%" *pass-count* *fail-count*)
  (zerop *fail-count*))

(unless (member :glish-running-master-suite *features*)
  (unless (run-side2-tests)
    (sb-ext:exit :code 1)))
