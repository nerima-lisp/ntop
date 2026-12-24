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

(defun %write-terminal-diff (diff output)
  (loop for previous = #\Nul then character
        for character across diff
        do (cond
             ((and (char= character #\Newline) (char/= previous #\Return))
              (write-char #\Return output)
              (write-char character output))
             ((and (char= character #\Space)
                   (= 2 (cl-tty-kit:char-width previous))))
             (t (write-char character output)))))
