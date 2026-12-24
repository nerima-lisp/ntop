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
  ;; Last rows drawn by btm 0.15.0 -b after f.
  (cl-weave:it-each
      ((2 "") (5 " Fro") (12 " Frozen, pr") (20 " Frozen, press 'f'")
       (30 " Frozen, press 'f' to unfreez") (31 " Frozen, press 'f' to unfreeze"))
      "cuts the frozen line at ~A columns as btm does"
      (columns expected)
    (let ((screen (%table-session-screen
                   (%table-session-press
                    (%open-table-session :process :columns columns :rows 12
                                                  :basic-p t)
                    "f"))))
      (cl-weave:expect
       (string-right-trim " " (cl-tty-kit:screen-row-string screen 11))
       :to-equal expected)))
  (cl-weave:it-each
      ((1 () "S") (5 () "Searc") (8 () "Search: ") (9 () "Search:  ")
       (5 ("x") "Searc") (8 ("x") "Search: ") (10 ("x") "Search: x "))
      "cuts the help search line at ~A columns after ~S"
      (columns keys expected)
    (let ((screen (%table-session-screen
                   (apply #'%table-session-press
                          (%open-table-session :process :columns columns :rows 12)
                          "?" "/" keys))))
      (cl-weave:expect
       (cl-tty-kit:screen-row-string screen 11) :to-equal expected)))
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
