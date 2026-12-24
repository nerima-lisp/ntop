(in-package #:ntop.test)

(cl-weave:describe "Help search style"
  (cl-weave:it-each
      (((:bold) t) (nil nil))
      "keeps the weight of a matched line drawn with ~S"
      (line-style bold-p)
    (let ((screen (cl-tty-kit:make-screen 12 1)))
      (ntop.app.presentation::%help-write-line
       screen 0 0 12 "CPU widget" line-style "cpu" '(:reverse))
      (let ((matched (cl-tty-kit:cell-style (cl-tty-kit:screen-cell screen 0 0)))
            (rest (cl-tty-kit:cell-style (cl-tty-kit:screen-cell screen 5 0))))
        (cl-weave:expect (and (member :reverse matched) t) :to-be t)
        (cl-weave:expect (and (member :bold matched) t) :to-be bold-p)
        (cl-weave:expect (member :reverse rest) :to-equal nil)))))
