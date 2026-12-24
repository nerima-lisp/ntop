(in-package #:ntop.test)

(defun %frozen-dialog-screen (&rest keys)
  "Return the screen after freezing the process table and pressing KEYS."
  (%table-session-screen
   (apply #'%table-session-press
          (%open-table-session :process :columns 120 :rows 40) "f" keys)))

(cl-weave:describe "Dialogs while the screen is frozen"
  (cl-weave:it "shows the frozen line without a dialog"
    (cl-weave:expect
     (string-trim " " (cl-tty-kit:screen-row-string (%frozen-dialog-screen) 39))
     :to-equal "Frozen, press 'f' to unfreeze"))
  (cl-weave:it-each
      ((("Delete") "Esc to close") (("?") " Help ") (("?" "/") " Help "))
      "leaves the last row blank after ~S"
      (keys title)
    (let ((screen (apply #'%frozen-dialog-screen keys)))
      (cl-weave:expect
       (not (null (search title (cl-tty-kit:screen-to-string screen)))) :to-be t)
      (cl-weave:expect
       (string-trim " " (cl-tty-kit:screen-row-string screen 39)) :to-equal "")))
  (cl-weave:it "pages help by the rows left above the status line"
    (let ((session (%table-session-press
                    (%open-table-session :process :columns 120 :rows 24)
                    "f" "?" "PageDown")))
      (cl-weave:expect
       (ntop.app.presentation:help-state-scroll-offset
        (gethash :help (%table-session-states session)))
       :to-equal 21)))
  (cl-weave:it "keeps the help frame above the last row"
    (let ((screen (%table-session-screen
                   (%table-session-press
                    (%open-table-session :process :columns 120 :rows 24) "f" "?"))))
      (cl-weave:expect
       (loop for row in '(0 22 23)
             collect (char (cl-tty-kit:screen-row-string screen row) 12))
       :to-equal '(#\┌ #\└ #\Space)))))
