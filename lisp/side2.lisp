;;;; side2.lisp — Optional read-only SIDE2 fleet inspection for glish via cl-side2
;;;;
;;;; Load via (asdf:load-system "glish/side2"). Core glish works without cl-side2 or side2d.
;;;; Strictly read-only: exposes fleet status, spaces, sessions, and terminal/transcript reads
;;;; over cl-side2's ws-unix-transport (or an injected mock-transport for testing).
;;;; Image-dump safe: never opens sockets or connects at load time.

(defpackage #:glish.side2
  (:use #:cl #:cl-side2)
  (:import-from #:glish.defcmd #:defcmd)
  (:import-from #:glish.data #:object-columns)
  (:export
   #:*side2-client*
   #:*side2-socket-path*
   #:*side2-connect-timeout-ms*
   #:connect-side2
   #:disconnect-side2
   #:side2-status
   #:side2-spaces
   #:side2-sessions
   #:side2-read))

(in-package #:glish.side2)

;;; ============================================================================
;;; Runtime-Only State (Image-Dump Safe: always NIL at load/dump time)
;;; ============================================================================

(defvar *side2-client* nil
  "Optional active SIDE2-CLIENT instance for interactive glish read-only queries.")

(defvar *side2-socket-path* nil
  "Optional override path for local side2d WS-over-UDS socket (NIL uses default-side2-ws-unix-path).")

(defvar *side2-connect-timeout-ms* 1500
  "Bounded timeout in milliseconds for initial WS-over-UDS handshake and welcome snapshot.")

;;; ============================================================================
;;; Glish Pretty-Table Introspection for cl-side2 CLOS Objects
;;; ============================================================================

(defmethod object-columns ((h side2-host))
  (list (cons "PEER" (host-peer-id h))
        (cons "DAEMON_ID" (host-daemon-id h))
        (cons "STATUS" (host-status h))
        (cons "EPOCH" (host-epoch h))
        (cons "CURSOR" (host-cursor h))))

(defmethod object-columns ((sp side2-space))
  (list (cons "PEER" (space-peer-id sp))
        (cons "SPACE_ID" (space-id sp))
        (cons "NAME" (space-name sp))
        (cons "CWD" (space-cwd sp))))

(defmethod object-columns ((s side2-session))
  (list (cons "PEER" (session-peer-id s))
        (cons "SESSION_ID" (session-id s))
        (cons "SPACE_ID" (or (session-space-id s) "-"))
        (cons "HARNESS" (session-harness s))
        (cons "STATE" (session-state s))
        (cons "ALIVE" (if (session-alive s) "yes" "no"))
        (cons "ATTN" (if (session-attention s) "!" ""))
        (cons "UNREAD" (if (session-unread s) "*" ""))
        (cons "NAME" (session-display-name s))))

(defmethod object-columns ((q side2-question))
  (list (cons "PEER" (question-peer-id q))
        (cons "PROMPT_ID" (question-prompt-id q))
        (cons "SESSION_ID" (question-session-id q))
        (cons "QUESTION" (question-text q))))

;;; ============================================================================
;;; Connection Lifecycle (Read-Only UDS Client)
;;; ============================================================================

(defun disconnect-side2 (&optional (client *side2-client*))
  "Cleanly close CLIENT (default *SIDE2-CLIENT*) and clear global reference if matching."
  (when client
    (ignore-errors (client-disconnect client))
    (when (eq client *side2-client*)
      (setf *side2-client* nil)))
  nil)

(defun connect-side2 (&key socket-path transport (protocol :v2) (timeout-ms *side2-connect-timeout-ms*))
  "Connect a read-only SIDE2-CLIENT over ws-unix-transport (or explicit TRANSPORT),
polling until the initial welcome snapshot arrives (or TIMEOUT-MS elapses)."
  (let* ((tr (or transport
                 (make-ws-unix-transport
                  :socket-path (or socket-path *side2-socket-path* (default-side2-ws-unix-path))
                  :subprotocol (if (eq protocol :v1) +ws-subprotocol-v1+ +ws-subprotocol-v2+))))
         (c (make-client :transport tr :protocol protocol))
         (got-welcome nil)
         (err-seen nil))
    (client-on-event c (lambda (kind payload)
                         (case kind
                           (:welcome (setf got-welcome t))
                           (:disconnected (unless got-welcome (setf err-seen payload))))))
    (client-connect c)
    (let ((deadline (+ (monotonic-ms) timeout-ms)))
      (loop while (and (not got-welcome)
                       (not err-seen)
                       (< (monotonic-ms) deadline))
            do (client-poll c (monotonic-ms))
               (unless (or got-welcome err-seen)
                 (if (transport-fd tr)
                     (sleep 0.005)
                     (return)))))
    (when err-seen
      (ignore-errors (client-disconnect c))
      (error 'side2-disconnected :reason (princ-to-string err-seen)))
    (setf *side2-client* c)
    c))

(defun %ensure-client (&key client socket-path)
  "Return explicit CLIENT, or poll existing *SIDE2-CLIENT*, or open a new local UDS connection."
  (cond
    (client
     (client-poll client (monotonic-ms))
     client)
    ((and *side2-client* (client-connected-p *side2-client*))
     (client-poll *side2-client* (monotonic-ms))
     *side2-client*)
    (t
     (connect-side2 :socket-path socket-path))))

;;; ============================================================================
;;; Read-Only Fleet Query Functions
;;; ============================================================================

(defun side2-status (&key client socket-path)
  "Return a plist summarizing the connected SIDE2 fleet state (read-only)."
  (let* ((c (%ensure-client :client client :socket-path socket-path))
         (f (client-fleet c)))
    (list :connected (client-connected-p c)
          :protocol (client-protocol c)
          :peer-id (fleet-default-peer-id f)
          :epoch (fleet-epoch f)
          :cursor (fleet-cursor f)
          :conn-generation (client-conn-generation c)
          :needs-resync (client-needs-resync-p c)
          :hosts (length (fleet-list-hosts f))
          :spaces (length (fleet-list-spaces f))
          :tabs (length (fleet-list-tabs f))
          :sessions (length (fleet-list-sessions f))
          :questions (length (fleet-list-questions f)))))

(defun side2-spaces (&key client socket-path peer-id)
  "Return a list of SIDE2-SPACE CLOS objects (read-only)."
  (let* ((c (%ensure-client :client client :socket-path socket-path))
         (f (client-fleet c)))
    (fleet-list-spaces f :peer-id peer-id)))

(defun side2-sessions (&key client socket-path peer-id space-id harness attention-only include-removed)
  "Return a list of SIDE2-SESSION CLOS objects matching optional filters (read-only)."
  (let* ((c (%ensure-client :client client :socket-path socket-path))
         (f (client-fleet c))
         (all (fleet-list-sessions f :peer-id peer-id :space-id space-id :include-removed include-removed)))
    (remove-if-not
     (lambda (s)
       (and (or (null harness) (string-equal (session-harness s) harness))
            (or (null attention-only) (session-attention s) (session-unread s))))
     all)))

(defun side2-read (session-id &key client socket-path peer-id (lines nil) transcript-p)
  "Read visible grid rows (or normalized transcript entries when TRANSCRIPT-P is T)
for SESSION-ID (strictly read-only; returns a string of joined lines or transcript entries)."
  (let* ((c (%ensure-client :client client :socket-path socket-path))
         (f (client-fleet c))
         (sid (parse-u64-id session-id))
         (s (fleet-find-session f sid :peer-id peer-id :include-removed t)))
    (unless s
      (error 'side2-error :reason (format nil "session ~D not found" sid)))
    (if transcript-p
        (let* ((entries (session-transcript-list s))
               (subset (if (and (integerp lines) (> lines 0) (> (length entries) lines))
                           (nthcdr (- (length entries) lines) entries)
                           entries)))
          subset)
        (let* ((g (session-grid s))
               (rows (grid-rows g))
               (all-lines (loop for y below rows collect (grid-row-text g y)))
               ;; Trim trailing completely empty rows for clean CLI output
               (trimmed (loop for rest on (reverse all-lines)
                              when (> (length (first rest)) 0)
                                return (nreverse rest)))
               (subset (if (and (integerp lines) (> lines 0) (> (length trimmed) lines))
                           (nthcdr (- (length trimmed) lines) trimmed)
                           trimmed)))
          (format nil "~{~A~^~%~}" subset)))))

;;; ============================================================================
;;; Interactive Read-Only Glish Shell Commands (DEFCMD)
;;; ============================================================================

(defcmd side2-status (&key (socket nil :short #\s :doc "Override side2d WS-over-UDS socket path"))
  "Show read-only SIDE2 fleet connection status and counts."
  (handler-case
      (let ((st (side2-status :socket-path socket)))
        (values 0 st))
    (error (e)
      (format *error-output* "side2-status: ~A~%" e)
      (values 1 nil))))

(defcmd side2-spaces (&key (peer nil :short #\p :doc "Filter by peer/host ID")
                           (socket nil :short #\s :doc "Override side2d WS-over-UDS socket path"))
  "List SIDE2 spaces as live CLOS objects / pretty TTY table (read-only)."
  (handler-case
      (values 0 (side2-spaces :peer-id peer :socket-path socket))
    (error (e)
      (format *error-output* "side2-spaces: ~A~%" e)
      (values 1 nil))))

(defcmd side2-sessions (&key (peer nil :short #\p :doc "Filter by peer/host ID")
                             (space nil :type :integer :doc "Filter by numeric space ID")
                             (harness nil :doc "Filter by agent harness (claude/codex/agy/shell)")
                             (attention nil :short #\a :flag t :doc "Only sessions needing attention/unread")
                             (socket nil :short #\s :doc "Override side2d WS-over-UDS socket path"))
  "List SIDE2 sessions as live CLOS objects / pretty TTY table (read-only)."
  (handler-case
      (values 0 (side2-sessions :peer-id peer :space-id space :harness harness
                                :attention-only attention :socket-path socket))
    (error (e)
      (format *error-output* "side2-sessions: ~A~%" e)
      (values 1 nil))))

(defcmd side2-read ((session-id :required :doc "Session ID (decimal uint64) to read")
                    &key (peer nil :short #\p :doc "Peer/host ID")
                         (lines nil :short #\n :type :integer :doc "Show last N lines/entries")
                         (transcript nil :short #\t :flag t :doc "Read normalized transcript entries instead of grid")
                         (socket nil :short #\s :doc "Override side2d WS-over-UDS socket path"))
  "Read visible screen text or transcript entries from a SIDE2 session (read-only)."
  (handler-case
      (values 0 (side2-read session-id :peer-id peer :lines lines
                            :transcript-p transcript :socket-path socket))
    (error (e)
      (format *error-output* "side2-read: ~A~%" e)
      (values 1 nil))))
