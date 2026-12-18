;;;; line-editor.lisp — Pure-CL multi-line terminal editor (Kitty keys, Emacs/Vi, λ(, λ> mode, highlight, completion)

(in-package #:glish.editor)

(defconstant +lambda-char+ (code-char #x03BB))

(defvar *editor-mode* :emacs
  "Active keymap mode for the line editor: :EMACS or :VI.")

(defvar *emit-osc-p* t
  "When T, emit OSC 7 (CWD) and OSC 133 (prompt/command/output/exit) markers on TTYs.")

(defvar *prompt-fn* nil
  "Optional user function (lambda (state lisp-mode-p) -> prompt-string) customizable in init.lisp.")

;;; Editor State (pure data model — unit-testable without a TTY)

(defstruct editor-state
  (text            ""     :type string)
  (cursor          0      :type fixnum)
  (mode            :emacs :type keyword)  ; :emacs or :vi
  (vi-state        :insert :type keyword) ; :insert or :normal
  (vi-pending-op   nil)                   ; nil, :delete, :change
  (lisp-mode-p     nil)
  (kill-ring       ""     :type string)
  (undo-stack      nil    :type list)
  (history         nil)                   ; glish.history:history-store
  (hist-index      nil)                   ; current index in history vector, or NIL when editing live buffer
  (hist-saved-text ""     :type string)
  (hist-prefix     ""     :type string)
  (search-mode-p   nil)
  (search-query    ""     :type string)
  (search-skip     0      :type fixnum)
  (search-match    nil)
  (completions     nil)                   ; glish.complete:completion-result or NIL
  (comp-index      -1     :type fixnum)
  (shell-state     nil)
  (done-p          nil)
  (result          nil)
  (eof-p           nil)
  (aborted-p       nil)
  (needs-clear-p   nil)
  ;; Cached autosuggestion & pre-parsed AST (eliminates redundant history scans & double-parse on Enter)
  (sugg-cache-store nil)
  (sugg-cache-rev   -1    :type fixnum)
  (sugg-cache-len   -1    :type fixnum)
  (sugg-cache-text  nil)
  (sugg-cache-value nil)
  (parsed-ast       nil)
  (parsed-text      nil))

(defun editor-text (ed) (editor-state-text ed))
(defun editor-cursor (ed) (editor-state-cursor ed))
(defun editor-mode (ed) (editor-state-mode ed))
(defun editor-vi-state (ed) (editor-state-vi-state ed))
(defun editor-lisp-mode-p (ed) (editor-state-lisp-mode-p ed))
(defun editor-kill-ring (ed) (editor-state-kill-ring ed))
(defun editor-history (ed) (editor-state-history ed))
(defun editor-search-mode-p (ed) (editor-state-search-mode-p ed))
(defun editor-search-query (ed) (editor-state-search-query ed))
(defun editor-completions (ed) (editor-state-completions ed))
(defun editor-done-p (ed) (editor-state-done-p ed))
(defun editor-result (ed) (editor-state-result ed))
(defun editor-eof-p (ed) (editor-state-eof-p ed))
(defun editor-aborted-p (ed) (editor-state-aborted-p ed))

;;; UTF-8 + ANSI / CSI / Kitty Keyboard Protocol input decoder

(defun utf8-seq-length (b0)
  (cond
    ((< b0 #x80) 1)
    ((= (logand b0 #xE0) #xC0) 2)
    ((= (logand b0 #xF0) #xE0) 3)
    ((= (logand b0 #xF8) #xF0) 4)
    (t 1)))

(defun decode-utf8-char (octets start end)
  (let* ((b0 (aref octets start))
         (need (utf8-seq-length b0)))
    (if (> (+ start need) end)
        (values nil start)
        (let ((slice (subseq octets start (+ start need))))
          (handler-case
              (let ((s (sb-ext:octets-to-string slice :external-format :utf-8)))
                (values (if (> (length s) 0) (char s 0) (code-char b0))
                        (+ start need)))
            (error ()
              (values (code-char b0) (1+ start))))))))

(defun parse-csi-params (str)
  "Split semicolon-separated decimal integers from CSI parameter string."
  (if (zerop (length str))
      nil
      (let ((out nil)
            (start 0)
            (len (length str)))
        (loop for i from 0 below len
              when (char= (char str i) #\;)
                do (push (or (ignore-errors (parse-integer (subseq str start i))) 0) out)
                   (setf start (1+ i)))
        (push (or (ignore-errors (parse-integer (subseq str start))) 0) out)
        (nreverse out))))

(defun decode-kitty-key (codepoint modifiers)
  "Decode Kitty Keyboard Protocol CSI <code> ; <mod> u event."
  (let* ((mod-bits (if (and modifiers (> modifiers 0)) (1- modifiers) 0))
         (shift-p (not (zerop (logand mod-bits 1))))
         (alt-p   (not (zerop (logand mod-bits 2))))
         (ctrl-p  (not (zerop (logand mod-bits 4)))))
    (cond
      ((= codepoint 27) '(:escape))
      ((= codepoint 13)
       (cond (shift-p '(:shift-enter))
             (alt-p   '(:alt-enter))
             (ctrl-p  '(:shift-enter))
             (t       '(:enter))))
      ((= codepoint 9)
       (if shift-p '(:shift-tab) '(:tab)))
      ((or (= codepoint 127) (= codepoint 8))
       (if alt-p '(:alt-backspace) '(:backspace)))
      ((and ctrl-p (>= codepoint 32) (< codepoint 127))
       (list :ctrl (char-downcase (code-char codepoint))))
      ((and alt-p (>= codepoint 32))
       (list :alt (char-downcase (code-char codepoint))))
      ((>= codepoint 32)
       (list :char (code-char codepoint)))
      (t '(:unknown)))))

(defun find-paste-end (octets start end)
  "Search for ESC [ 2 0 1 ~ in OCTETS[START..END]. Return index of ESC or NIL."
  (let ((pat #(27 91 50 48 49 126))) ; \e[201~
    (loop for i from start to (- end 6)
          when (loop for j from 0 below 6
                     always (= (aref octets (+ i j)) (aref pat j)))
            return i)))

(defun decode-key-bytes (octets &optional (start 0) (end (length octets)))
  "Decode the next key event from byte vector OCTETS[START..END].
Returns (values key-event next-index). Returns (values NIL start) if incomplete."
  (when (>= start end)
    (return-from decode-key-bytes (values nil start)))
  (let ((b0 (aref octets start)))
    (cond
      ;; ESC sequence
      ((= b0 27)
       (when (= (1+ start) end)
         (return-from decode-key-bytes (values '(:escape) (1+ start))))
       (let ((b1 (aref octets (1+ start))))
         (cond
           ;; CSI: ESC [
           ((= b1 91)
            (let ((i (+ start 2)))
              (loop while (and (< i end)
                               (let ((b (aref octets i)))
                                 (or (and (>= b #x30) (<= b #x3F))
                                     (and (>= b #x20) (<= b #x2F)))))
                    do (incf i))
              (when (>= i end)
                (return-from decode-key-bytes (values nil start)))
              (let* ((final (code-char (aref octets i)))
                     (param-str (map 'string #'code-char (subseq octets (+ start 2) i)))
                     ;; Strip Kitty sub-parameters after ':' (e.g., 108:76;3 -> 108;3)
                     (clean-params
                       (with-output-to-string (out)
                         (let ((skip nil))
                           (loop for ch across param-str
                                 do (cond
                                      ((char= ch #\;) (setf skip nil) (write-char ch out))
                                      ((char= ch #\:) (setf skip t))
                                      ((not skip) (write-char ch out)))))))
                     (params (parse-csi-params clean-params))
                     (next (1+ i)))
                (case final
                  (#\u (values (decode-kitty-key (or (first params) 0) (second params)) next))
                  (#\A (values '(:up) next))
                  (#\B (values '(:down) next))
                  (#\C (values (if (eql (second params) 5) '(:ctrl-right) '(:right)) next))
                  (#\D (values (if (eql (second params) 5) '(:ctrl-left) '(:left)) next))
                  (#\H (values '(:home) next))
                  (#\F (values '(:end) next))
                  (#\Z (values '(:shift-tab) next))
                  (#\~
                   (case (first params)
                     (1 (values '(:home) next))
                     (3 (values '(:delete) next))
                     (4 (values '(:end) next))
                     (7 (values '(:home) next))
                     (8 (values '(:end) next))
                     (200
                      ;; Bracketed paste start
                      (let ((pend (find-paste-end octets next end)))
                        (if pend
                            (let ((str (handler-case
                                           (sb-ext:octets-to-string (subseq octets next pend)
                                                                    :external-format :utf-8)
                                         (error () ""))))
                              (values (list :paste str) (+ pend 6)))
                            (values nil start))))
                     (otherwise (values '(:unknown) next))))
                  (otherwise (values '(:unknown) next))))))
           ;; SS3: ESC O
           ((= b1 79)
            (if (< (+ start 2) end)
                (let ((ch (code-char (aref octets (+ start 2)))))
                  (values (case ch
                            (#\A '(:up))
                            (#\B '(:down))
                            (#\C '(:right))
                            (#\D '(:left))
                            (#\H '(:home))
                            (#\F '(:end))
                            (otherwise '(:unknown)))
                          (+ start 3)))
                (values nil start)))
           ;; Alt+Enter / Alt+Backspace / Alt+<char>
           ((or (= b1 13) (= b1 10))
            (values '(:alt-enter) (+ start 2)))
           ((or (= b1 127) (= b1 8))
            (values '(:alt-backspace) (+ start 2)))
           ((>= b1 32)
            (multiple-value-bind (ch next) (decode-utf8-char octets (1+ start) end)
              (if ch
                  (values (list :alt (char-downcase ch)) next)
                  (values nil start))))
           (t (values '(:escape) (1+ start))))))
      ;; CR / LF
      ((or (= b0 13) (= b0 10))
       (values '(:enter) (1+ start)))
      ;; Tab
      ((= b0 9)
       (values '(:tab) (1+ start)))
      ;; Backspace (DEL or BS)
      ((or (= b0 127) (= b0 8))
       (values '(:backspace) (1+ start)))
      ;; Control keys Ctrl-A (1) .. Ctrl-Z (26)
      ((and (>= b0 1) (<= b0 26))
       (values (list :ctrl (code-char (+ (char-code #\a) (1- b0)))) (1+ start)))
      ;; Normal UTF-8 character
      ((>= b0 32)
       (multiple-value-bind (ch next) (decode-utf8-char octets start end)
         (if ch
             (values (list :char ch) next)
             (values nil start))))
      (t (values '(:unknown) (1+ start))))))

;;; Buffer manipulation helpers

(defun push-undo (ed)
  (push (cons (editor-state-text ed) (editor-state-cursor ed))
        (editor-state-undo-stack ed))
  (when (> (length (editor-state-undo-stack ed)) 100)
    (setf (editor-state-undo-stack ed)
          (subseq (editor-state-undo-stack ed) 0 100))))

(defun editor-undo (ed)
  (when (editor-state-undo-stack ed)
    (destructuring-bind (old-text . old-cur) (pop (editor-state-undo-stack ed))
      (setf (editor-state-text ed) old-text
            (editor-state-cursor ed) (min old-cur (length old-text))))))

(defun clear-transient-ui (ed)
  (setf (editor-state-completions ed) nil
        (editor-state-comp-index ed) -1))

(defun insert-str (ed str)
  (push-undo ed)
  (clear-transient-ui ed)
  (let* ((txt (editor-state-text ed))
         (cur (editor-state-cursor ed)))
    (setf (editor-state-text ed)
          (concatenate 'string (subseq txt 0 cur) str (subseq txt cur))
          (editor-state-cursor ed) (+ cur (length str))
          (editor-state-hist-index ed) nil)))

(defun delete-range (ed start end &key save-kill-p)
  (let* ((txt (editor-state-text ed))
         (s (max 0 (min start (length txt))))
         (e (max s (min end (length txt)))))
    (when (< s e)
      (push-undo ed)
      (clear-transient-ui ed)
      (when save-kill-p
        (setf (editor-state-kill-ring ed) (subseq txt s e)))
      (setf (editor-state-text ed) (concatenate 'string (subseq txt 0 s) (subseq txt e))
            (editor-state-cursor ed) s
            (editor-state-hist-index ed) nil))))

(defun line-bounds-at (text pos)
  "Return (values line-start line-end) around POS in TEXT."
  (let* ((len (length text))
         (p (max 0 (min pos len)))
         (ls (or (position #\Newline text :end p :from-end t) -1))
         (le (or (position #\Newline text :start p) len)))
    (values (1+ ls) le)))

(defun cursor-line-col (text pos)
  "Return (values line-index col-index total-lines) (0-based)."
  (let ((line 0) (col 0) (total 1))
    (loop for i from 0 below (length text)
          for c = (char text i)
          do (when (< i pos)
               (if (char= c #\Newline)
                   (progn (incf line) (setf col 0))
                   (incf col)))
             (when (char= c #\Newline)
               (incf total)))
    (values line col total)))

(defun move-vertical-in-buffer (ed delta)
  "Move cursor up (delta=-1) or down (delta=+1) inside a multi-line buffer. Return T if moved."
  (let ((txt (editor-state-text ed))
        (cur (editor-state-cursor ed)))
    (multiple-value-bind (line col total) (cursor-line-col txt cur)
      (let ((target-line (+ line delta)))
        (when (and (>= target-line 0) (< target-line total))
          (let ((cur-line 0)
                (idx 0)
                (len (length txt)))
            (loop while (and (< idx len) (< cur-line target-line))
                  do (when (char= (char txt idx) #\Newline)
                       (incf cur-line))
                     (incf idx))
            (let ((line-end (or (position #\Newline txt :start idx) len)))
              (setf (editor-state-cursor ed) (min line-end (+ idx col)))
              t)))))))

(defun word-char-p (c)
  (or (alphanumericp c) (char= c #\_) (char= c #\-)))

(defun prev-word-pos (text pos)
  (let ((i (min pos (length text))))
    (loop while (and (> i 0) (not (word-char-p (char text (1- i))))) do (decf i))
    (loop while (and (> i 0) (word-char-p (char text (1- i)))) do (decf i))
    i))

(defun next-word-pos (text pos)
  (let ((i (min pos (length text)))
        (len (length text)))
    (loop while (and (< i len) (word-char-p (char text i))) do (incf i))
    (loop while (and (< i len) (not (word-char-p (char text i)))) do (incf i))
    i))

;;; Autosuggestion & Completeness Checking

(defun editor-suggestion (ed)
  "Return Fish-style ghost autosuggestion suffix for ED, or NIL.
Caches (store, revision, history-len, buffer-text) -> suggestion so cursor-only
movements and repeated frame renders do not rescan history."
  (let ((txt (editor-state-text ed))
        (cur (editor-state-cursor ed))
        (store (editor-state-history ed)))
    (when (and store
               (> (length txt) 0)
               (= cur (length txt))
               (not (find #\Newline txt))
               (not (editor-state-search-mode-p ed))
               (not (editor-state-completions ed)))
      (let ((rev (glish.history:history-store-revision store))
            (hlen (length (glish.history:history-entries store))))
        (when (and (eq store (editor-state-sugg-cache-store ed))
                   (= rev (editor-state-sugg-cache-rev ed))
                   (= hlen (editor-state-sugg-cache-len ed))
                   (equal txt (editor-state-sugg-cache-text ed)))
          (return-from editor-suggestion (editor-state-sugg-cache-value ed)))
        (let ((sugg
                (multiple-value-bind (entry idx) (glish.history:search-history-prefix store txt)
                  (declare (ignore idx))
                  (when entry
                    (let ((cmd (glish.history:history-entry-cmd entry)))
                      (when (and (> (length cmd) (length txt))
                                 (not (find #\Newline cmd)))
                        (subseq cmd (length txt))))))))
          (setf (editor-state-sugg-cache-store ed) store
                (editor-state-sugg-cache-rev ed) rev
                (editor-state-sugg-cache-len ed) hlen
                (editor-state-sugg-cache-text ed) txt
                (editor-state-sugg-cache-value ed) sugg)
          sugg)))))

(defun lisp-buffer-incomplete-p (text)
  "Return T if TEXT in λ> REPL mode has an unclosed S-expression, string, or block comment."
  (let ((trimmed (string-trim '(#\Space #\Tab #\Newline #\Return) text)))
    (when (zerop (length trimmed))
      (return-from lisp-buffer-incomplete-p nil))
    (let ((wrapped (concatenate 'string ",(" trimmed ")")))
      (declare (ignore wrapped))
      ;; Check balanced parens/strings/comments by scanning as ",(progn <text>)"?
      ;; Easier: scan via glish.parser::scan-balanced-lisp-sexp on "(progn \n<text>\n)"?
      ;; Wait: if text has unclosed '(' then "(progn " + text + ")" will hit EOF before depth=0!
      ;; Test by prepending ",(" and NOT closing it, checking if text itself closes cleanly:
      (handler-case
          (let ((i 0)
                (len (length trimmed))
                (depth 0))
            (loop while (< i len)
                  do (let ((c (char trimmed i)))
                       (cond
                         ((char= c #\() (incf depth) (incf i))
                         ((char= c #\)) (decf depth) (incf i))
                         ((char= c #\")
                          (incf i)
                          (loop
                            (when (>= i len) (return-from lisp-buffer-incomplete-p t))
                            (let ((sc (char trimmed i)))
                              (incf i)
                              (cond ((char= sc #\\) (when (>= i len) (return-from lisp-buffer-incomplete-p t)) (incf i))
                                    ((char= sc #\") (return))))))
                         ((char= c #\;)
                          (loop while (and (< i len) (char/= (char trimmed i) #\Newline)) do (incf i)))
                         ((and (char= c #\#) (< (1+ i) len) (char= (char trimmed (1+ i)) #\\))
                          (incf i 3))
                         ((and (char= c #\#) (< (1+ i) len) (char= (char trimmed (1+ i)) #\|))
                          (incf i 2)
                          (let ((bd 1))
                            (loop while (> bd 0)
                                  do (when (>= i len) (return-from lisp-buffer-incomplete-p t))
                                     (cond
                                       ((and (char= (char trimmed i) #\#) (< (1+ i) len) (char= (char trimmed (1+ i)) #\|))
                                        (incf bd) (incf i 2))
                                       ((and (char= (char trimmed i) #\|) (< (1+ i) len) (char= (char trimmed (1+ i)) #\#))
                                        (decf bd) (incf i 2))
                                       (t (incf i))))))
                         ((char= c #\|)
                          (incf i)
                          (loop
                            (when (>= i len) (return-from lisp-buffer-incomplete-p t))
                            (let ((bc (char trimmed i)))
                              (incf i)
                              (when (char= bc #\|) (return)))))
                         (t (incf i)))))
            (> depth 0))
        (error () nil)))))

(defun input-incomplete-p (ed)
  (let ((txt (editor-state-text ed)))
    (if (editor-state-lisp-mode-p ed)
        (progn
          (setf (editor-state-parsed-ast ed) nil
                (editor-state-parsed-text ed) nil)
          (lisp-buffer-incomplete-p txt))
        (handler-case
            (let ((ast (glish.parser:parse-input txt)))
              (setf (editor-state-parsed-ast ed) ast
                    (editor-state-parsed-text ed) txt)
              nil)
          (glish.ast:incomplete-input-error ()
            (setf (editor-state-parsed-ast ed) nil
                  (editor-state-parsed-text ed) nil)
            t)
          (glish.ast:glish-parse-error ()
            (setf (editor-state-parsed-ast ed) nil
                  (editor-state-parsed-text ed) nil)
            nil)))))

;;; History navigation

(defun history-move-prev (ed)
  (let ((store (editor-state-history ed)))
    (when (null store) (return-from history-move-prev nil))
    (when (null (editor-state-hist-index ed))
      (setf (editor-state-hist-saved-text ed) (editor-state-text ed)
            (editor-state-hist-prefix ed) (editor-state-text ed)))
    (multiple-value-bind (entry idx)
        (glish.history:search-history-prefix store (editor-state-hist-prefix ed)
                                             :from-index (editor-state-hist-index ed))
      (when entry
        (setf (editor-state-hist-index ed) idx
              (editor-state-text ed) (glish.history:history-entry-cmd entry)
              (editor-state-cursor ed) (length (editor-state-text ed)))
        t))))

(defun history-move-next (ed)
  (let ((store (editor-state-history ed))
        (cur-idx (editor-state-hist-index ed)))
    (when (or (null store) (null cur-idx))
      (return-from history-move-next nil))
    (let* ((vec (glish.history:history-entries store))
           (prefix (editor-state-hist-prefix ed))
           (plen (length prefix)))
      (loop for i from (1+ cur-idx) below (length vec)
            for cmd = (glish.history:history-entry-cmd (aref vec i))
            when (and (>= (length cmd) plen) (string= cmd prefix :end1 plen))
              do (setf (editor-state-hist-index ed) i
                       (editor-state-text ed) cmd
                       (editor-state-cursor ed) (length cmd))
                 (return-from history-move-next t))
      ;; Back to original unsent buffer
      (setf (editor-state-hist-index ed) nil
            (editor-state-text ed) (editor-state-hist-saved-text ed)
            (editor-state-cursor ed) (length (editor-state-text ed)))
      t)))

;;; Tab completion action

(defun apply-completion-choice (ed res choice)
  (let* ((txt (editor-state-text ed))
         (s (glish.complete:completion-start res))
         (e (glish.complete:completion-end res))
         (suffix (if (and (= (editor-cursor ed) (length txt))
                          (not (eq (glish.complete:completion-kind res) :lisp))
                          (not (and (plusp s) (char= #\" (char txt (1- s)))))
                          (not (member (char choice (1- (length choice))) '(#\/ #\:))))
                     " " "")))
    (push-undo ed)
    (setf (editor-state-text ed) (concatenate 'string (subseq txt 0 s) choice suffix (subseq txt e))
          (editor-state-cursor ed) (+ s (length choice) (length suffix))
          (editor-state-hist-index ed) nil)))

(defun handle-tab-complete (ed &key reverse-p)
  (let* ((result (glish.complete:complete-input (editor-state-text ed)
                                                (editor-state-cursor ed)
                                                (editor-state-shell-state ed)
                                                :lisp-mode-p (editor-state-lisp-mode-p ed)))
         (count (length (glish.complete:completion-items result))))
    (when (plusp count)
      (setf (editor-state-completions ed) result
            (editor-state-comp-index ed) (if reverse-p (1- count) 0)))))

(defun handle-completion-key (ed key)
  "Return true when the menu consumed KEY. Browsing never mutates the input."
  (let* ((result (editor-state-completions ed))
         (items (glish.complete:completion-items result))
         (index (editor-state-comp-index ed)))
    (case (first key)
      ((:tab :down :right :shift-tab :up :left)
       (let ((delta (if (member (first key) '(:shift-tab :up :left)) -1 1)))
         (setf (editor-state-comp-index ed) (mod (+ index delta) (length items))))
       t)
      (:enter
       (clear-transient-ui ed)
       (apply-completion-choice ed result (glish.complete:candidate-text (aref items index)))
       t)
      (otherwise
       (clear-transient-ui ed)
       (or (eq (first key) :escape) (equal key '(:ctrl #\g)))))))

;;; Ctrl-R Reverse Incremental Search

(defun update-search-match (ed)
  (multiple-value-bind (entry idx)
      (glish.history:search-history-substring (editor-state-history ed)
                                              (editor-state-search-query ed)
                                              :skip (editor-state-search-skip ed))
    (declare (ignore idx))
    (setf (editor-state-search-match ed)
          (when entry (glish.history:history-entry-cmd entry)))))

(defun handle-search-key (ed key)
  (case (first key)
    (:ctrl
     (case (second key)
       (#\r (incf (editor-state-search-skip ed))
            (update-search-match ed))
       ((#\g #\c)
        (setf (editor-state-search-mode-p ed) nil
              (editor-state-search-query ed) ""
              (editor-state-search-skip ed) 0
              (editor-state-search-match ed) nil))
       (otherwise
        (when (editor-state-search-match ed)
          (setf (editor-state-text ed) (editor-state-search-match ed)
                (editor-state-cursor ed) (length (editor-state-text ed))))
        (setf (editor-state-search-mode-p ed) nil))))
    (:escape
     (setf (editor-state-search-mode-p ed) nil))
    (:enter
     (when (editor-state-search-match ed)
       (setf (editor-state-text ed) (editor-state-search-match ed)
             (editor-state-cursor ed) (length (editor-state-text ed))))
     (setf (editor-state-search-mode-p ed) nil))
    (:backspace
     (let ((q (editor-state-search-query ed)))
       (when (> (length q) 0)
         (setf (editor-state-search-query ed) (subseq q 0 (1- (length q)))
               (editor-state-search-skip ed) 0)
         (update-search-match ed))))
    (:char
     (setf (editor-state-search-query ed)
           (concatenate 'string (editor-state-search-query ed) (string (second key)))
           (editor-state-search-skip ed) 0)
     (update-search-match ed))
    (otherwise
     (when (editor-state-search-match ed)
       (setf (editor-state-text ed) (editor-state-search-match ed)
             (editor-state-cursor ed) (length (editor-state-text ed))))
     (setf (editor-state-search-mode-p ed) nil))))

;;; Vi Normal Mode handler

(defun handle-vi-normal-key (ed key)
  (let ((txt (editor-state-text ed))
        (cur (editor-state-cursor ed))
        (pending (editor-state-vi-pending-op ed)))
    (case (first key)
      (:enter
       (setf (editor-state-vi-pending-op ed) nil)
       (handle-submit ed))
      (:ctrl
       (setf (editor-state-vi-pending-op ed) nil)
       (case (second key)
         (#\c (setf (editor-state-aborted-p ed) t (editor-state-done-p ed) t))
         (#\l (setf (editor-state-needs-clear-p ed) t))
         (#\r (setf (editor-state-search-mode-p ed) t
                    (editor-state-search-query ed) ""
                    (editor-state-search-skip ed) 0)
              (update-search-match ed))))
      (:alt
       (setf (editor-state-vi-pending-op ed) nil)
       (case (second key)
         (#\m (setf (editor-state-lisp-mode-p ed) (not (editor-state-lisp-mode-p ed))))
         (#\l (setf (editor-state-vi-state ed) :insert)
              (insert-str ed (format nil "~C(" +lambda-char+)))))
      (:char
       (let ((ch (second key)))
         (cond
           ;; Second key of d/c operator
           (pending
            (setf (editor-state-vi-pending-op ed) nil)
            (case ch
              ((#\d #\c)
               (multiple-value-bind (ls le) (line-bounds-at txt cur)
                 (delete-range ed ls (min (length txt) (if (< le (length txt)) (1+ le) le))
                               :save-kill-p t)
                 (when (eq pending :change)
                   (setf (editor-state-vi-state ed) :insert))))
              (#\w
               (delete-range ed cur (next-word-pos txt cur) :save-kill-p t)
               (when (eq pending :change) (setf (editor-state-vi-state ed) :insert)))
              (#\$
               (multiple-value-bind (ls le) (line-bounds-at txt cur)
                 (declare (ignore ls))
                 (delete-range ed cur le :save-kill-p t)
                 (when (eq pending :change) (setf (editor-state-vi-state ed) :insert))))))
           (t
            (case ch
              (#\i (setf (editor-state-vi-state ed) :insert))
              (#\a (setf (editor-state-vi-state ed) :insert
                         (editor-state-cursor ed) (min (length txt) (1+ cur))))
              (#\I (multiple-value-bind (ls le) (line-bounds-at txt cur)
                     (declare (ignore le))
                     (setf (editor-state-cursor ed) ls (editor-state-vi-state ed) :insert)))
              (#\A (multiple-value-bind (ls le) (line-bounds-at txt cur)
                     (declare (ignore ls))
                     (setf (editor-state-cursor ed) le (editor-state-vi-state ed) :insert)))
              (#\h (when (> cur 0) (decf (editor-state-cursor ed))))
              (#\l (when (< cur (length txt)) (incf (editor-state-cursor ed))))
              (#\k (unless (move-vertical-in-buffer ed -1) (history-move-prev ed)))
              (#\j (unless (move-vertical-in-buffer ed 1) (history-move-next ed)))
              (#\0 (multiple-value-bind (ls le) (line-bounds-at txt cur)
                     (declare (ignore le))
                     (setf (editor-state-cursor ed) ls)))
              (#\$ (multiple-value-bind (ls le) (line-bounds-at txt cur)
                     (setf (editor-state-cursor ed) (max ls (1- le)))))
              (#\w (setf (editor-state-cursor ed) (next-word-pos txt cur)))
              (#\b (setf (editor-state-cursor ed) (prev-word-pos txt cur)))
              (#\x (when (< cur (length txt)) (delete-range ed cur (1+ cur) :save-kill-p t)))
              (#\D (multiple-value-bind (ls le) (line-bounds-at txt cur)
                     (declare (ignore ls))
                     (delete-range ed cur le :save-kill-p t)))
              (#\C (multiple-value-bind (ls le) (line-bounds-at txt cur)
                     (declare (ignore ls))
                     (delete-range ed cur le :save-kill-p t)
                     (setf (editor-state-vi-state ed) :insert)))
              (#\d (setf (editor-state-vi-pending-op ed) :delete))
              (#\c (setf (editor-state-vi-pending-op ed) :change))
              (#\p (let ((y (editor-state-kill-ring ed)))
                     (when (> (length y) 0)
                       (setf (editor-state-cursor ed) (min (length txt) (1+ cur)))
                       (insert-str ed y))))
              (#\P (let ((y (editor-state-kill-ring ed)))
                     (when (> (length y) 0) (insert-str ed y))))
              (#\u (editor-undo ed)))))))
      (:left  (when (> cur 0) (decf (editor-state-cursor ed))))
      (:right (when (< cur (length txt)) (incf (editor-state-cursor ed))))
      (:up    (unless (move-vertical-in-buffer ed -1) (history-move-prev ed)))
      (:down  (unless (move-vertical-in-buffer ed 1) (history-move-next ed))))))

;;; Enter / Submit with auto-multiline continuation

(defun handle-submit (ed)
  (clear-transient-ui ed)
  (if (input-incomplete-p ed)
      (insert-str ed (format nil "~%  "))
      (setf (editor-state-done-p ed) t
            (editor-state-result ed) (editor-state-text ed))))

;;; Main Key Dispatcher (Emacs + Vi Insert)

(defun editor-handle-key (ed key)
  "Apply decoded KEY event to EDITOR-STATE ED."
  (when (and (editor-state-completions ed) (handle-completion-key ed key))
    (return-from editor-handle-key))
  (when (editor-state-search-mode-p ed)
    (return-from editor-handle-key (handle-search-key ed key)))
  (when (and (eq (editor-state-mode ed) :vi)
             (eq (editor-state-vi-state ed) :normal))
    (return-from editor-handle-key (handle-vi-normal-key ed key)))
  (let ((txt (editor-state-text ed))
        (cur (editor-state-cursor ed)))
    (case (first key)
      (:char
       (insert-str ed (string (second key))))
      (:paste
       (insert-str ed (second key)))
      (:enter
       (handle-submit ed))
      ((:shift-enter :alt-enter)
       (insert-str ed (string #\Newline)))
      (:escape
       (clear-transient-ui ed)
       (when (eq (editor-state-mode ed) :vi)
         (setf (editor-state-vi-state ed) :normal
               (editor-state-cursor ed) (max 0 (1- cur)))))
      (:tab
       (handle-tab-complete ed :reverse-p nil))
      (:shift-tab
       (handle-tab-complete ed :reverse-p t))
      (:backspace
       (when (> cur 0)
         (delete-range ed (1- cur) cur)))
      (:delete
       (when (< cur (length txt))
         (delete-range ed cur (1+ cur))))
      (:alt-backspace
       (delete-range ed (prev-word-pos txt cur) cur :save-kill-p t))
      (:left
       (clear-transient-ui ed)
       (when (> cur 0) (decf (editor-state-cursor ed))))
      (:right
       (clear-transient-ui ed)
       (if (< cur (length txt))
           (incf (editor-state-cursor ed))
           (let ((sugg (editor-suggestion ed)))
             (when sugg (insert-str ed sugg)))))
      (:ctrl-left
       (clear-transient-ui ed)
       (setf (editor-state-cursor ed) (prev-word-pos txt cur)))
      (:ctrl-right
       (clear-transient-ui ed)
       (setf (editor-state-cursor ed) (next-word-pos txt cur)))
      (:home
       (clear-transient-ui ed)
       (multiple-value-bind (ls le) (line-bounds-at txt cur)
         (declare (ignore le))
         (setf (editor-state-cursor ed) ls)))
      (:end
       (clear-transient-ui ed)
       (multiple-value-bind (ls le) (line-bounds-at txt cur)
         (declare (ignore ls))
         (if (< cur le)
             (setf (editor-state-cursor ed) le)
             (let ((sugg (editor-suggestion ed)))
               (when sugg (insert-str ed sugg))))))
      (:up
       (clear-transient-ui ed)
       (unless (move-vertical-in-buffer ed -1)
         (history-move-prev ed)))
      (:down
       (clear-transient-ui ed)
       (unless (move-vertical-in-buffer ed 1)
         (history-move-next ed)))
      (:alt
       (case (second key)
         ;; Signature glish shortcuts: Alt+L inserts λ(, Alt+M toggles λ> REPL mode!
         (#\l (insert-str ed (format nil "~C(" +lambda-char+)))
         (#\m (setf (editor-state-lisp-mode-p ed) (not (editor-state-lisp-mode-p ed))))
         (#\b (setf (editor-state-cursor ed) (prev-word-pos txt cur)))
         (#\f (setf (editor-state-cursor ed) (next-word-pos txt cur)))
         (#\d (delete-range ed cur (next-word-pos txt cur) :save-kill-p t))))
      (:ctrl
       (case (second key)
         (#\a (multiple-value-bind (ls le) (line-bounds-at txt cur)
                (declare (ignore le))
                (setf (editor-state-cursor ed) ls)))
         (#\e (multiple-value-bind (ls le) (line-bounds-at txt cur)
                (declare (ignore ls))
                (if (< cur le)
                    (setf (editor-state-cursor ed) le)
                    (let ((sugg (editor-suggestion ed)))
                      (when sugg (insert-str ed sugg))))))
         (#\b (when (> cur 0) (decf (editor-state-cursor ed))))
         (#\f (if (< cur (length txt))
                  (incf (editor-state-cursor ed))
                  (let ((sugg (editor-suggestion ed)))
                    (when sugg (insert-str ed sugg)))))
         (#\p (unless (move-vertical-in-buffer ed -1) (history-move-prev ed)))
         (#\n (unless (move-vertical-in-buffer ed 1) (history-move-next ed)))
         (#\k (multiple-value-bind (ls le) (line-bounds-at txt cur)
                (declare (ignore ls))
                (delete-range ed cur le :save-kill-p t)))
         (#\u (multiple-value-bind (ls le) (line-bounds-at txt cur)
                (declare (ignore le))
                (delete-range ed ls cur :save-kill-p t)))
         (#\w (delete-range ed (prev-word-pos txt cur) cur :save-kill-p t))
         (#\y (when (> (length (editor-state-kill-ring ed)) 0)
                (insert-str ed (editor-state-kill-ring ed))))
         (#\d (if (zerop (length txt))
                  (setf (editor-state-eof-p ed) t (editor-state-done-p ed) t)
                  (when (< cur (length txt)) (delete-range ed cur (1+ cur)))))
         (#\c (setf (editor-state-aborted-p ed) t (editor-state-done-p ed) t))
         (#\l (setf (editor-state-needs-clear-p ed) t))
         (#\r (setf (editor-state-search-mode-p ed) t
                    (editor-state-search-query ed) ""
                    (editor-state-search-skip ed) 0)
              (update-search-match ed))
         (#\_ (editor-undo ed)))))))

;;; Matching-paren finder & live syntax highlighting

(defun find-matching-paren (text cursor)
  "If TEXT has '(' or ')' at CURSOR or (1- CURSOR), return (cons open-idx close-idx) else NIL."
  (let* ((len (length text))
         (idx (cond
                ((and (< cursor len) (member (char text cursor) '(#\( #\)))) cursor)
                ((and (> cursor 0) (member (char text (1- cursor)) '(#\( #\)))) (1- cursor))
                (t nil))))
    (when (null idx)
      (return-from find-matching-paren nil))
    (let ((ch (char text idx)))
      (if (char= ch #\()
          ;; Scan forward
          (let ((depth 0))
            (loop for i from idx below len
                  for c = (char text i)
                  do (cond ((char= c #\() (incf depth))
                           ((char= c #\))
                            (decf depth)
                            (when (zerop depth)
                              (return-from find-matching-paren (cons idx i)))))))
          ;; Scan backward
          (let ((depth 0))
            (loop for i from idx downto 0
                  for c = (char text i)
                  do (cond ((char= c #\)) (incf depth))
                           ((char= c #\()
                            (decf depth)
                            (when (zerop depth)
                              (return-from find-matching-paren (cons i idx))))))))
      nil)))

(defparameter *shell-keywords*
  '("if" "then" "elif" "else" "fi" "for" "in" "do" "done" "while" "until" "case" "esac" "function" "{" "}" "!"))

(defun command-exists-p (name state)
  (or (member name *shell-keywords* :test #'string=)
      (not (null (glish.defcmd:find-defcmd name)))
      (not (null (glish.builtins:find-builtin name)))
      (and state (not (null (glish.env:shell-alias state name))))
      (and state (not (null (glish.env:shell-function state name))))
      (glish.builtins:command-in-path-p name state)))

(defun highlight-spans (text state &key lisp-mode-p)
  "Compute non-overlapping syntax highlight spans (start end style) for TEXT."
  (let ((len (length text))
        (i 0)
        (spans nil)
        (cmd-pos-p (not lisp-mode-p)))
    (flet ((emit (s e style)
             (when (< s e) (push (list s e style) spans))))
      (when lisp-mode-p
        ;; Lightweight Lisp highlighter for λ> mode
        (loop while (< i len)
              do (let ((c (char text i)))
                   (cond
                     ((member c '(#\( #\))) (emit i (1+ i) :lisp-delim) (incf i))
                     ((char= c #\;)
                      (let ((st i))
                        (loop while (and (< i len) (char/= (char text i) #\Newline)) do (incf i))
                        (emit st i :comment)))
                     ((char= c #\")
                      (let ((st i))
                        (incf i)
                        (loop while (< i len)
                              do (let ((sc (char text i)))
                                   (incf i)
                                   (cond ((char= sc #\\) (when (< i len) (incf i)))
                                         ((char= sc #\") (return)))))
                        (emit st i :string)))
                     ((char= c #\:)
                      (let ((st i))
                        (loop while (and (< i len) (glish.complete::lisp-sym-char-p (char text i))) do (incf i))
                        (emit st i :var)))
                     (t
                      (let ((st i))
                        (incf i)
                        (loop while (and (< i len)
                                         (not (member (char text i) '(#\( #\) #\; #\" #\:))))
                              do (incf i))
                        (emit st i :lisp-body))))))
        (return-from highlight-spans (nreverse spans)))
      ;; Shell + quasiquote highlighter
      (loop while (< i len)
            do (let ((c (char text i)))
                 (cond
                   ((member c '(#\Space #\Tab #\Return))
                    (incf i))
                   ((char= c #\Newline)
                    (setf cmd-pos-p t)
                    (incf i))
                   ((char= c #\#)
                    (let ((st i))
                      (loop while (and (< i len) (char/= (char text i) #\Newline)) do (incf i))
                      (emit st i :comment)))
                   ((member c '(#\| #\& #\; #\< #\> #\( #\)))
                    (let ((st i))
                      (incf i)
                      (when (and (< i len) (member (char text i) '(#\| #\& #\> #\<)))
                        (incf i))
                      (emit st i :operator)
                      (when (member c '(#\| #\& #\; #\()) (setf cmd-pos-p t))))
                   ((and (or (char= c #\,) (char= c +lambda-char+))
                         (< (1+ i) len)
                         (or (char= (char text (1+ i)) #\()
                             (and (< (+ i 2) len)
                                  (char= (char text (1+ i)) #\@)
                                  (char= (char text (+ i 2)) #\())))
                    (let* ((st i)
                           (splice-p (char= (char text (1+ i)) #\@))
                           (open-idx (+ i (if splice-p 2 1))))
                      (emit st (1+ open-idx) :lisp-delim)
                      (setf i (1+ open-idx))
                      (let ((body-start i)
                            (depth 1))
                        (loop while (and (< i len) (> depth 0))
                              do (let ((lc (char text i)))
                                   (cond
                                     ((char= lc #\")
                                      (incf i)
                                      (loop while (< i len)
                                            do (let ((sc (char text i)))
                                                 (incf i)
                                                 (cond ((char= sc #\\) (when (< i len) (incf i)))
                                                       ((char= sc #\") (return))))))
                                     ((char= lc #\() (incf depth) (incf i))
                                     ((char= lc #\))
                                      (decf depth)
                                      (if (zerop depth)
                                          (progn
                                            (emit body-start i :lisp-body)
                                            (emit i (1+ i) :lisp-delim)
                                            (incf i))
                                          (incf i)))
                                     (t (incf i)))))
                        (when (> depth 0)
                          (emit body-start i :lisp-body)))
                      (setf cmd-pos-p nil)))
                   ((char= c #\')
                    (let ((st i))
                      (incf i)
                      (loop while (and (< i len) (char/= (char text i) #\')) do (incf i))
                      (when (< i len) (incf i))
                      (emit st i :string)
                      (setf cmd-pos-p nil)))
                   ((char= c #\")
                    (let ((st i))
                      (incf i)
                      (loop while (< i len)
                            do (let ((dc (char text i)))
                                 (incf i)
                                 (cond ((char= dc #\\) (when (< i len) (incf i)))
                                       ((char= dc #\") (return)))))
                      (emit st i :string)
                      (setf cmd-pos-p nil)))
                   ((char= c #\$)
                    (let ((st i))
                      (incf i)
                      (if (and (< i len) (char= (char text i) #\{))
                          (progn
                            (loop while (and (< i len) (char/= (char text i) #\})) do (incf i))
                            (when (< i len) (incf i)))
                          (loop while (and (< i len)
                                           (or (alphanumericp (char text i))
                                               (member (char text i) '(#\_ #\? #\$ #\! #\# #\@ #\*))))
                                do (incf i)))
                      (emit st i :var)
                      (setf cmd-pos-p nil)))
                   (t
                    (let ((st i))
                      (loop while (and (< i len)
                                       (not (member (char text i)
                                                    '(#\Space #\Tab #\Newline #\Return #\| #\& #\; #\< #\> #\( #\) #\' #\" #\$))))
                            do (incf i))
                      (let ((word (subseq text st i)))
                        (cond
                          ((member word *shell-keywords* :test #'string=)
                           (emit st i :keyword)
                           (when (member word '("then" "do" "else" "elif" "{" "!") :test #'string=)
                             (setf cmd-pos-p t)))
                          (cmd-pos-p
                           (if (find #\= word)
                               (emit st i :var)
                               (progn
                                 (emit st i (if (command-exists-p word state) :command-ok :command-bad))
                                 (setf cmd-pos-p nil))))
                          (t (emit st i :default))))))))))
    (nreverse spans)))

;;; ANSI Renderer

(defun style-ansi-code (style)
  (case style
    (:command-ok  "32")     ; green
    (:command-bad "31")     ; red
    (:keyword     "1;34")   ; bold blue
    (:string      "33")     ; yellow
    (:var         "36")     ; cyan
    (:operator    "35")     ; magenta
    (:comment     "90")     ; dim gray
    (:lisp-delim  "1;35")   ; bold bright magenta
    (:lisp-body   "95")     ; soft violet
    (otherwise    nil)))

(defun strip-ansi-length (str)
  "Visible character width of STR ignoring CSI/OSC escape sequences."
  (let ((count 0)
        (i 0)
        (len (length str)))
    (loop while (< i len)
          do (let ((c (char str i)))
               (cond
                 ((= (char-code c) 27)
                  (incf i)
                  (when (< i len)
                    (let ((n (char str i)))
                      (cond
                        ((char= n #\[)
                         (incf i)
                         (loop while (and (< i len)
                                          (not (and (>= (char-code (char str i)) #x40)
                                                    (<= (char-code (char str i)) #x7E))))
                               do (incf i))
                         (when (< i len) (incf i)))
                        ((char= n #\])
                         (incf i)
                         (loop while (< i len)
                               do (cond
                                    ((= (char-code (char str i)) 7) (incf i) (return))
                                    ((and (= (char-code (char str i)) 27)
                                          (< (1+ i) len)
                                          (char= (char str (1+ i)) #\\))
                                     (incf i 2) (return))
                                    (t (incf i)))))
                        (t (incf i))))))
                 (t (incf count (cell-width c)) (incf i)))))
    count))

(defun default-prompt (state lisp-mode-p &optional vi-mode-tag)
  "Delegate to glish.prompt:render-prompt (themes: :lilac, :powerline, :minimal, plus PS1 fallback)."
  (glish.prompt:render-prompt state
                              :lisp-mode-p lisp-mode-p
                              :vi-tag vi-mode-tag
                              :jobs-count (length (glish.jobs:list-jobs))))

(defun render-editor-frame (ed prompt-str cols &key (prev-cursor-row 0) rprompt-str
                                               (rows 24) prev-panel)
  "Return the ANSI frame, new cursor row and optional panel for the next redraw."
  ;; While browsing, only the selection can change. A resize, new query or
  ;; dismissal takes the full redraw path, erasing the old panel with ED.
  (when (and prev-panel (eq (editor-completions ed) (panel-result prev-panel))
             (= cols (panel-cols prev-panel)) (= rows (panel-rows prev-panel)))
    (let ((panel (copy-panel prev-panel)))
      (setf (panel-lines panel)
            (completion-panel-lines (editor-completions ed) (editor-state-comp-index ed)
                                    cols (- rows prev-cursor-row (panel-offset panel) 1)))
      (return-from render-editor-frame
        (values (with-output-to-string (out)
                  (format out "~C[?25l" #\Escape)
                  (draw-panel out panel prev-panel)
                  (format out "~C[?25h" #\Escape))
                prev-cursor-row panel))))
  (let* ((txt (editor-state-text ed))
         (cur (editor-state-cursor ed))
         (esc (code-char 27))
         (prompt-w (strip-ansi-length prompt-str))
         (cont-prefix (if (> cols 4) "  │ " ""))
         (cont-w (length cont-prefix))
         (panel nil)
         (spans (highlight-spans txt (editor-state-shell-state ed)
                                 :lisp-mode-p (editor-state-lisp-mode-p ed)))
         (paren-pair (find-matching-paren txt cur))
         (style-map (make-array (length txt) :initial-element :default))
         (out (make-string-output-stream))
         (total-rows 1)
         (cur-row 0)
         (cur-col prompt-w)
         (first-row-end-col prompt-w))
    (dolist (sp spans)
      (destructuring-bind (s e st) sp
        (loop for idx from s below (min e (length txt))
              do (setf (aref style-map idx) st))))
    ;; Hide cursor & return to origin of previous frame
    (format out "~C[?25l" esc)
    (when (> prev-cursor-row 0)
      (format out "~C[~DA" esc prev-cursor-row))
    (format out "~C~C[J" #\Return esc)
    ;; Draw prompt + highlighted multi-line buffer
    (write-string prompt-str out)
    (let ((row (if (plusp cols) (floor prompt-w cols) 0))
          (col (if (plusp cols) (mod prompt-w cols) prompt-w))
          (active-ansi nil))
      (when (and (plusp row) (zerop col))
        (format out "~C~C" #\Return #\Newline))
      (flet ((set-ansi (code)
               (unless (equal code active-ansi)
                 (if code
                     (format out "~C[0;~Am" esc code)
                     (format out "~C[0m" esc))
                 (setf active-ansi code))))
        (loop for i from 0 below (length txt)
              for ch = (char txt i)
              do (when (= i cur)
                   (setf cur-row row cur-col col))
                 (cond
                   ((char= ch #\Newline)
                    (when (zerop row) (setf first-row-end-col col))
                    (set-ansi nil)
                    (format out "~C~C~C[90m~A~C[0m" #\Return #\Newline esc cont-prefix esc)
                    (incf row)
                    (setf col cont-w))
                   (t
                    (let* ((match-p (and paren-pair (or (= i (car paren-pair)) (= i (cdr paren-pair)))))
                           (code (if match-p "1;7;35" (style-ansi-code (aref style-map i)))))
                      (set-ansi code)
                      (write-char ch out)
                      (incf col (cell-width ch))
                      (when (and (> cols 0) (>= col cols))
                        ;; Force deferred autowrap before any cursor motion.
                        (when (= col cols) (format out "~C~C" #\Return #\Newline))
                        (when (zerop row) (setf first-row-end-col cols))
                        (incf row)
                        (setf col (if (> col cols) (cell-width ch) 0)))))))
        (when (= cur (length txt))
          (setf cur-row row cur-col col))
        ;; Inline ghost autosuggestion
        (let ((sugg (editor-suggestion ed)))
          (when sugg
            (set-ansi "90")
            (let* ((avail (max 0 (- cols col 1)))
                   (shown (fit-text sugg avail)))
              (write-string shown out)
              (incf col (strip-ansi-length shown)))))
        (when (zerop row)
          (setf first-row-end-col col))
        (set-ansi nil)
        (setf total-rows (1+ row))))
    ;; Draw right-aligned RPROMPT on row 0 if there is comfortable space (>= 2 cols gap)
    (when (and rprompt-str (> (length rprompt-str) 0) (> cols 0) (= total-rows 1))
      (let ((rlen (strip-ansi-length rprompt-str)))
        (when (and (> rlen 0) (<= (+ first-row-end-col 2 rlen) cols))
          (let ((pad (- cols first-row-end-col rlen)))
            (dotimes (k pad) (write-char #\Space out))
            (write-string rprompt-str out)))))
    ;; Optional Ctrl-R search bar or completion menu below input
    (let ((extra-rows 0))
      (cond
        ((editor-state-search-mode-p ed)
         (format out "~C~C~C[36m(reverse-i-search)`~A': ~C[0m~A"
                 #\Return #\Newline esc
                 (editor-state-search-query ed) esc
                 (or (editor-state-search-match ed) "(no match)"))
         (setf extra-rows 1))
        ((editor-completions ed)
         (let ((lines (completion-panel-lines (editor-completions ed) (editor-state-comp-index ed)
                                              cols (- rows total-rows))))
           (when lines
             (setf extra-rows (length lines)
                   panel (make-panel :result (editor-completions ed) :cols cols :rows rows
                                     :offset (- total-rows cur-row 1) :lines lines))
             ;; Reserve room by scrolling *before* saving the editing cursor.
             ;; A saved absolute position would otherwise be wrong near the bottom.
             (dotimes (i extra-rows) (format out "~C~C" #\Return #\Newline))))))
      ;; Reposition cursor back to (cur-row, cur-col)
      (let ((bottom-row (+ (1- total-rows) extra-rows)))
        (when (> bottom-row cur-row)
          (format out "~C[~DA" esc (- bottom-row cur-row))))
      (format out "~C" #\Return)
      (when (> cur-col 0)
        (format out "~C[~DC" esc cur-col))
      (when panel (draw-panel out panel))
      (format out "~C[?25h" esc))
    (values (get-output-stream-string out) cur-row panel)))

;;; Interactive TTY Loop

(defun tty-write (fd str)
  (when (> (length str) 0)
    (glish.posix:fd-write-all-string fd str)))

(defun read-interactive-line (shell-state history-store &key (lisp-mode-p nil) (tty-fd 0) (out-fd 1))
  "Run the pure-CL interactive multi-line editor on TTY-FD.
Returns (values text-or-nil status lisp-mode-p) where status is :OK, :EOF, or :ABORT."
  (let* ((ed (make-editor-state :mode *editor-mode*
                                :lisp-mode-p lisp-mode-p
                                :history history-store
                                :shell-state shell-state))
         (raw-handle (glish.posix:tty-raw-enter tty-fd))
         (sig-fd (glish.posix:signal-fd))
         (esc (code-char 27))
         (pending (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0))
         (prev-row 0)
         (prev-panel nil))
    (flet ((compute-prompt ()
             (let ((vi-tag (when (eq (editor-state-mode ed) :vi)
                             (if (eq (editor-state-vi-state ed) :normal) "[N]" "[I]"))))
               (if *prompt-fn*
                   (handler-case (funcall *prompt-fn* shell-state (editor-state-lisp-mode-p ed))
                     (error () (default-prompt shell-state (editor-state-lisp-mode-p ed) vi-tag)))
                   (default-prompt shell-state (editor-state-lisp-mode-p ed) vi-tag))))
           (compute-rprompt ()
             (unless *prompt-fn*
               (glish.prompt:render-rprompt shell-state
                                            :lisp-mode-p (editor-state-lisp-mode-p ed)
                                            :jobs-count (length (glish.jobs:list-jobs)))))
           (term-size ()
             (multiple-value-bind (r c) (ignore-errors (glish.posix:tty-size tty-fd))
               (values (if (and r (plusp r)) r 24) (if (and c (plusp c)) c 80)))))
      (unwind-protect
           (progn
             ;; Enable bracketed paste + Kitty keyboard disambiguate mode
             (tty-write out-fd (format nil "~C[?2004h~C[>1u" esc esc))
             ;; Emit OSC 7 (CWD) and OSC 133;A (prompt start)
             (when *emit-osc-p*
               (tty-write out-fd (format nil "~C]7;file://~A~C\\~C]133;A~C\\"
                                         esc (glish.env:shell-cwd shell-state) esc esc esc)))
             (loop
               (when (editor-state-needs-clear-p ed)
                 (tty-write out-fd (format nil "~C[2J~C[H" esc esc))
                 (setf (editor-state-needs-clear-p ed) nil
                       prev-row 0))
               (multiple-value-bind (rows cols) (term-size)
                 (multiple-value-bind (frame new-row panel)
                     (render-editor-frame ed (compute-prompt) cols :rows rows
                                          :prev-cursor-row prev-row :prev-panel prev-panel
                                          :rprompt-str (compute-rprompt))
                   (tty-write out-fd frame)
                   (setf prev-row new-row prev-panel panel)
                   ;; Never intercept Enter or arrows for an invisible menu.
                   (when (and (editor-completions ed) (null panel))
                     (clear-transient-ui ed))))
               (when (editor-state-done-p ed)
                 (return))
               ;; Wait for stdin or signal self-pipe
               (let ((mask (glish.posix:poll-fds tty-fd sig-fd -1)))
                 (when (not (zerop (logand mask 2)))
                   (let ((sigs (glish.posix:signal-drain)))
                     (when (member :sigint sigs)
                       (setf (editor-state-aborted-p ed) t
                             (editor-state-done-p ed) t))))
                 (when (not (zerop (logand mask 1)))
                   (let ((chunk (glish.posix:fd-read-bytes tty-fd 256)))
                     (if (zerop (length chunk))
                         (setf (editor-state-eof-p ed) t (editor-state-done-p ed) t)
                         (progn
                           (loop for b across chunk do (vector-push-extend b pending))
                           ;; Decode all complete key events in pending buffer
                           (let ((idx 0)
                                 (len (length pending)))
                             (loop while (< idx len)
                                   do (multiple-value-bind (ev next)
                                          (decode-key-bytes pending idx len)
                                        (if ev
                                            (progn
                                              (editor-handle-key ed ev)
                                              (setf idx next)
                                              (when (editor-state-done-p ed) (return)))
                                            (return))))
                             ;; Compact remaining bytes
                             (let ((rem (- len idx)))
                               (when (> idx 0)
                                 (replace pending pending :start1 0 :start2 idx :end2 len)
                                 (setf (fill-pointer pending) rem))))))))))
             ;; Finalize display line cleanly (clear completions/search, advance newline)
             (setf (editor-state-completions ed) nil
                   (editor-state-search-mode-p ed) nil)
             (multiple-value-bind (frame new-row)
                 (render-editor-frame ed (compute-prompt) (nth-value 1 (term-size)) :prev-cursor-row prev-row)
               (declare (ignore new-row))
               (tty-write out-fd frame))
             (tty-write out-fd (format nil "~C~C" #\Return #\Newline))
             (when (and *emit-osc-p* (not (editor-state-eof-p ed)) (not (editor-state-aborted-p ed)))
               (tty-write out-fd (format nil "~C]133;C~C\\" esc esc)))
             (cond
               ((editor-state-eof-p ed)     (values nil :eof (editor-state-lisp-mode-p ed) nil nil))
               ((editor-state-aborted-p ed) (values nil :abort (editor-state-lisp-mode-p ed) nil nil))
               (t
                (let* ((res (editor-state-result ed))
                       (cached-p (and (not (editor-state-lisp-mode-p ed))
                                      (equal (editor-state-parsed-text ed) res))))
                  (values res :ok (editor-state-lisp-mode-p ed)
                          (when cached-p (editor-state-parsed-ast ed))
                          cached-p)))))
        ;; Always disable Kitty keys, bracketed paste, and restore raw termios
        (ignore-errors (tty-write out-fd (format nil "~C[<u~C[?2004l" esc esc)))
        (ignore-errors (glish.posix:tty-raw-leave tty-fd raw-handle))))))
