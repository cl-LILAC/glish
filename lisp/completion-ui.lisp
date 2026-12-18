;;;; completion-ui.lisp — Bounded completion layout and in-place ANSI updates

(in-package #:glish.editor)

(defun cell-width (ch)
  (cond ((< (char-code ch) 128) 1)
        ((member (sb-unicode:general-category ch) '(:mn :me :cf)) 0)
        ((member (sb-unicode:east-asian-width ch) '(:w :f)) 2)
        (t 1)))

(defun plain-text (string)
  "Collapse whitespace and discard terminal controls in untrusted metadata."
  (with-output-to-string (out)
    (let ((space nil))
      (loop for ch across string
            do (cond ((or (char= ch #\Space)
                          (member (sb-unicode:general-category ch) '(:cc :cf :zl :zp)))
                      (when (plusp (file-position out)) (setf space t)))
                     (t (when space (write-char #\Space out) (setf space nil))
                        (write-char ch out)))))))

(defun fitting-end (string width)
  (loop for ch across string for i from 0
        when (minusp (decf width (cell-width ch))) return i
        finally (return (length string))))

(defun fit-text (text width &optional pad)
  (let* ((end (fitting-end text width))
         (shown (cond ((zerop width) "")
                      ((< end (length text))
                       (concatenate 'string (subseq text 0 (fitting-end text (1- width))) "…"))
                      (t text))))
    (if pad
        (concatenate 'string shown (make-string (- width (reduce #'+ shown :key #'cell-width))
                                                :initial-element #\Space))
        shown)))

(defun wrap-text (string width limit)
  "Wrap at word boundaries, splitting long names and marking clipped tails."
  (loop with text = (plain-text string)
        for row from 1 to limit
        for end = (fitting-end text width)
        while (plusp (length text))
        if (or (= row limit) (= end (length text)) (zerop end))
          collect (fit-text text width) and do (setf text "")
        else
          do (setf end (or (position #\Space text :end (1+ end) :from-end t) end))
          and collect (subseq text 0 end)
          and do (setf text (string-left-trim " " (subseq text end)))))

(defun panel-style (code text)
  (format nil "~C[~Am~A~C[0m" #\Escape code text #\Escape))

(defun candidate-row (item active width)
  (let* ((badge (string-downcase (glish.complete:candidate-kind item)))
         (badge-width (if (>= width 19) (min 10 (floor width 3)) 0))
         (marker (if (>= width 6) (if active "> " "  ") ""))
         (label (if (plusp badge-width)
                    (concatenate 'string (fit-text badge badge-width t) " ") ""))
         (text (plain-text (glish.complete:candidate-text item)))
         (room (- width (length marker) (length label)))
         ;; Long qualified names and paths tend to differ only at the end.
         (name (if (= (length text) (fitting-end text room))
                   (fit-text text room t)
                   (reverse (fit-text (reverse text) room t)))))
    (if active
        (panel-style "1;7" (concatenate 'string marker label name))
        (concatenate 'string marker (panel-style "36" label) name))))

(defun documentation-rows (item width height)
  (let* ((signature (glish.complete:candidate-signature item))
         (summary (glish.complete:candidate-summary item))
         (options (glish.complete:candidate-options item))
         (commands (glish.complete:candidate-subcommands item))
         (extra (remove nil (list (when commands (format nil "Choices  ~{~A~^  ~}" commands))
                                  (when options (format nil "Options  ~{~A~^  ~}" options)))))
         (usage (wrap-text signature width (if (>= height 5) 2 1)))
         (room (max 1 (- height (length usage) (length extra)))))
    (let* ((body (when summary (wrap-text summary width (min 3 room))))
           (remaining (- height (length usage) (length body))))
      (append (mapcar (lambda (s) (panel-style "1;36" s)) usage)
              body
              (loop for (s . rest) on extra
                    for lines = (wrap-text s width (max 1 (- remaining (length rest))))
                    do (decf remaining (length lines))
                    append (mapcar (lambda (line) (panel-style "33" line)) lines))))))

(defun completion-panel-lines (result selected cols available)
  "Return styled rows below the input. Leave the final column free of autowrap.
Wide screens put documentation beside the list, narrow ones stack it below."
  (let* ((items (glish.complete:completion-items result))
         (count (length items))
         (width (min 119 (1- cols))))
    (when (and (plusp width) (plusp available) (plusp count))
      (let* ((index (mod selected count))
             (item (aref items index))
             (wide (>= width 75))
             (header (>= available 3))
             (footer (and (>= available 7) (>= width 34)))
             (budget (- available (if header 1 0) (if footer 1 0)))
             (left (if wide (min 44 (floor width 2)) width))
             (right (if wide (- width left 3) width))
             (visible (min count 8 (if wide budget (max 1 (floor budget 2)))))
             (offset (max 0 (min (- count visible) (- index (floor visible 2)))))
             (limit (min 6 (if wide budget (- budget visible))))
             (docs (when (plusp limit) (documentation-rows item right limit)))
             ;; Reserve a stable viewport while cycling. Single matches only
             ;; need enough room for the documentation actually present.
             (doc-height (if (= count 1) (min limit (length docs)) limit))
             (rows (loop for i from offset below (+ offset visible)
                         collect (candidate-row (aref items i) (= index i) left))))
        (append
         (when header
           (list (panel-style "1;34"
                              (fit-text (format nil "~D/~D  ~A" (1+ index) count
                                                (plain-text (or (glish.complete:candidate-source item) "")))
                                        width))))
         (if wide
             (loop repeat (max visible doc-height)
                   collect (concatenate 'string (or (pop rows) (make-string left :initial-element #\Space))
                                        (panel-style "90" " │ ") (or (pop docs) "")))
             (append rows (loop repeat doc-height collect (or (pop docs) ""))))
         (when footer
           (list (panel-style "90" (if (>= width 55)
                                       "Tab / Shift-Tab or arrows   Enter accept   Esc cancel"
                                       "Tab move   Enter accept   Esc back")))))))))

(defstruct panel
  result cols rows offset lines)

(defun draw-panel (out panel &optional previous)
  "The first frame has already reserved space, including at screen bottom.
Save the input cursor, repaint only changed lines, clear tails and restore it."
  (let ((old (and previous (panel-lines previous)))
        (distance (panel-offset panel)))
    (format out "~C7" #\Escape)
    (loop for line in (panel-lines panel)
          do (incf distance)
             (unless (equal line (pop old))
               (format out "~C[~DB~C~A~C[K" #\Escape distance #\Return line #\Escape)
               (setf distance 0)))
    (format out "~C8" #\Escape)))
