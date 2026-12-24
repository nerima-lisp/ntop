(in-package #:ntop.app.application)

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
