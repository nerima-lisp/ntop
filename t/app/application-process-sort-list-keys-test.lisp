(in-package #:ntop.test)

(defun %sort-list-session (&rest keys)
  (apply #'%table-session-press
         (%open-table-session :process :columns 120 :rows 40) keys))

(cl-weave:describe "Keys in the process sort list"
  (cl-weave:it "shows the column names without their keys"
    (let ((session (%sort-list-session "s")))
      (cl-weave:expect
       (loop for area in (%table-session-areas-in session :process :sort-choice)
             for rectangle = (ntop.ui:clickable-area-rectangle area)
             for x = (ntop.ui:rectangle-x rectangle)
             collect (string-trim
                      " │"
                      (subseq (cl-tty-kit:screen-row-string
                               (%table-session-screen session)
                               (ntop.ui:rectangle-y rectangle))
                              x (+ x 9))))
       :to-equal '("PID" "Name" "CPU%" "Mem%"))))
  (cl-weave:it-each
      ((("j") 3) (("Down") 3) (("k") 1) (("Up") 1)
       (("Home") 0) (("End") 3) (("G") 3)
       (("PageUp") 0) (("PageDown") 3) (("Ctrl+U") 0) (("Ctrl+D") 3))
      "moves the choice with ~S"
      (keys expected)
    (let ((session (apply #'%sort-list-session "s" keys)))
      (cl-weave:expect (%panel-session-list-index session) :to-equal expected)
      (cl-weave:expect (%table-session-index session :process) :to-equal 0)))
  (cl-weave:it "closes the list with F6"
    (cl-weave:expect
     (%panel-session-list-open-p (%sort-list-session "F6")) :to-be t)
    (cl-weave:expect
     (%panel-session-list-open-p (%sort-list-session "F6" "F6")) :to-be nil))
  (cl-weave:it-each
      ((("s" "I")) (("s" "Enter")))
      "reverses the current column with ~S"
      (keys)
    (cl-weave:expect
     (not (null (%table-session-find-text
                 (apply #'%sort-list-session keys) :process "CPU%(c)▲")))
     :to-be t)))
