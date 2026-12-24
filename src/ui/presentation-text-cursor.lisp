(in-package #:ntop.ui)

(defun next-text-cursor (text cursor)
  "Return the end of the grapheme cluster of TEXT at CURSOR."
  (or (find cursor (cl-tty-kit:grapheme-boundaries text) :test #'<)
      (length text)))

(defun previous-text-cursor (text cursor)
  "Return the start of the grapheme cluster of TEXT before CURSOR."
  (or (find cursor (cl-tty-kit:grapheme-boundaries text)
            :test #'> :from-end t)
      0))

(defun %flag-letter-p (character)
  (char<= (code-char #x1F1E6) character (code-char #x1F1FF)))

(defun grapheme-cell-text (grapheme)
  "Return the text that draws GRAPHEME with one character in each cell.
Marks that Unicode cannot join to their base are left out."
  (check-type grapheme string)
  (if (and (plusp (length grapheme)) (every #'%flag-letter-p grapheme))
      grapheme
      (let* ((width (cl-tty-kit:grapheme-width grapheme))
             (visible (truncate-table-text
                       (remove-if (lambda (character)
                                    (zerop (cl-tty-kit:char-width character)))
                                  (compose-display-text grapheme))
                       width)))
        (concatenate 'string visible
                     (make-string (- width (chart-text-width visible))
                                  :initial-element #\Space)))))
