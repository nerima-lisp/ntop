(in-package #:ntop.ui)

(defun next-text-cursor (text cursor)
  "Return the end of the grapheme cluster of TEXT at CURSOR."
  (cl-tty-kit:do-grapheme-boundaries (start end text :result (length text))
    (when (> end cursor)
      (return end))))

(defun previous-text-cursor (text cursor)
  "Return the start of the grapheme cluster of TEXT before CURSOR."
  (cl-tty-kit:do-grapheme-boundaries (start end text :result 0)
    (when (>= end cursor)
      (return start))))

(defun previous-word-cursor (text cursor)
  "Return where the word before CURSOR in TEXT starts, past any space after it."
  (let* ((word-end (position-if-not #'sb-unicode:whitespace-p text
                                    :end cursor :from-end t))
         (space (and word-end
                     (position-if #'sb-unicode:whitespace-p text
                                  :end word-end :from-end t))))
    (if space (1+ space) 0)))

(defun next-word-cursor (text cursor)
  "Return where the word after the one at CURSOR in TEXT starts."
  (let ((space (position-if #'sb-unicode:whitespace-p text :start cursor)))
    (or (and space
             (position-if-not #'sb-unicode:whitespace-p text :start space))
        (length text))))
