(in-package #:ntop.test)

(defun %terminal-output-screen (text)
  (let ((screen (cl-tty-kit:make-screen 12 1)))
    (cl-tty-kit:screen-write-string screen 0 0 text)
    screen))

(defun %terminal-output (text previous-text)
  (let ((diff (with-output-to-string (output)
                (cl-tty-kit:render-diff
                 (%terminal-output-screen text)
                 (and previous-text (%terminal-output-screen previous-text))
                 output))))
    (with-output-to-string (output)
      (ntop.app.application::%write-terminal-diff diff output))))

(cl-weave:describe "terminal output"
  (cl-weave:it-each
      (("日c" nil "日c") ("日本語 c" nil "日本語 c") ("a日 b" nil "a日 b")
       ("日c" "xyz" "日c") ("日本c" "日xyz" "本c"))
      "writes nothing for the right half of a wide character"
      (text previous expected)
    (cl-weave:expect (and (search expected (%terminal-output text previous)) t)
                     :to-be t))
  (cl-weave:it "adds a carriage return only where one is missing"
    (cl-weave:expect
     (with-output-to-string (output)
       (ntop.app.application::%write-terminal-diff
        (format nil "a~%b~C~%" #\Return) output))
     :to-equal
     (format nil "a~C~%b~C~%" #\Return #\Return))))
