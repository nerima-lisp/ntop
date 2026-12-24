(in-package #:ntop.test)

(defun %panel-keys-dialog (session)
  (ntop.app.domain:app-state-active-dialog (%table-session-state session)))

(cl-weave:describe "Keys that work above the process sort list"
  (cl-weave:it "freezes and expands with the list still in use"
    (let ((session (%sort-list-session "s" "f" "e")))
      (cl-weave:expect
       (ntop.app.domain:app-state-paused-p (%table-session-state session)) :to-be t)
      (cl-weave:expect
       (ntop.app.domain:app-state-expanded-p (%table-session-state session))
       :to-be t)
      (cl-weave:expect (%panel-keys-dialog session) :to-be :process-sort)))
  (cl-weave:it "returns to the list after help"
    (let ((session (%sort-list-session "s" "?")))
      (cl-weave:expect (%panel-keys-dialog session) :to-be :help)
      (%table-session-press session "Escape")
      (cl-weave:expect (%panel-keys-dialog session) :to-be :process-sort)))
  (cl-weave:it "leaves the table focused after help opened from the table"
    (cl-weave:expect
     (%panel-keys-dialog (%sort-list-session "?" "Escape")) :to-be nil)))

(cl-weave:describe "Reset with Ctrl+R like btm 0.15.0"
  (cl-weave:it "resumes a frozen screen"
    (let ((session (%sort-list-session "f" "Ctrl+R")))
      (cl-weave:expect
       (ntop.app.domain:app-state-paused-p (%table-session-state session))
       :to-be nil)
      (%table-session-collect session 3)
      (cl-weave:expect
       (not (null (%table-session-find-text session :process "proc02")))
       :to-be t)))
  (cl-weave:it-each
      ((("f")) (("s")) (("/")) (("?")))
      "shows the next sample after ~S"
      (keys)
    (let ((session (apply #'%sort-list-session (append keys '("Ctrl+R")))))
      (%table-session-collect session 3)
      (cl-weave:expect
       (ntop.app.domain:collection-snapshot-sampled-at
        (ntop.app.application::%composition-current-snapshot
         (%table-session-composition session)))
       :to-equal 3d0)))
  (cl-weave:it "clears the search text and keeps the box in use"
    (let ((session (%sort-list-session "/" "p" "Ctrl+R")))
      (cl-weave:expect (%panel-session-query session) :to-equal "")
      (cl-weave:expect (%panel-keys-dialog session) :to-be :process-search)))
  (cl-weave:it "keeps the sort list in use"
    (cl-weave:expect
     (%panel-keys-dialog (%sort-list-session "s" "Ctrl+R")) :to-be :process-sort))
  (cl-weave:it-each
      ((("?") nil) (("s" "?") :process-sort))
      "closes help opened by ~S"
      (keys expected)
    (cl-weave:expect
     (%panel-keys-dialog (apply #'%sort-list-session (append keys '("Ctrl+R"))))
     :to-be expected))
  (cl-weave:it "keeps the expanded widget"
    (cl-weave:expect
     (ntop.app.domain:app-state-expanded-p
      (%table-session-state (%sort-list-session "e" "Ctrl+R")))
     :to-be t)))

(cl-weave:describe "Sort keys of columns that are not shown"
  (cl-weave:it-each
      (("C") ("M"))
      "leaves the order alone with ~A when there is no GPU"
      (key)
    (cl-weave:expect
     (%table-session-sorted-p (%sort-list-session key) :process "CPU%(c)▼" "proc00")
     :to-be t)))
