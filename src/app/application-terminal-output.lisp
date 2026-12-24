(in-package #:ntop.app.application)

(defun %screen-diff (screen previous)
  "Return the output that turns PREVIOUS, a frame of the same size, into SCREEN.
A dense RENDER-DIFF is a clear followed by every cell, so the clear is redundant
over PREVIOUS and would expose a blank screen."
  (let ((diff (with-output-to-string (output)
                (cl-tty-kit:render-diff screen previous output)))
        (clear (cl-tty-kit:ansi-clear-screen)))
    (if (and previous (uiop:string-prefix-p clear diff))
        (subseq diff (length clear))
        diff)))

(defun %zero-width-graphic-char-p (character)
  (and (char> character (code-char #x9F))
       (zerop (cl-tty-kit:char-width character))))

(defun %write-terminal-diff (diff output)
  "Write DIFF to OUTPUT so that every screen cell covers its own terminal column.
A zero-width character owns a cell but moves no cursor, so a blank replaces it."
  (loop for previous = #\Nul then character
        for character across diff
        do (cond
             ((and (char= character #\Newline) (char/= previous #\Return))
              (write-char #\Return output)
              (write-char character output))
             ((and (char= character #\Space)
                   (= 2 (cl-tty-kit:char-width previous))))
             ((%zero-width-graphic-char-p character)
              (write-char #\Space output))
             (t (write-char character output)))))
