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
     :to-be t))
  (cl-weave:it-each
      ((("Tab" "s" "Home" "Enter") (:count :descending))
       (("Tab" "s" "Home" "Enter" "s" "Enter") (:count :ascending))
       (("s" "Home" "Enter") (:pid :ascending)))
      "sorts by the first column as btm 0.15.0 does after ~S"
      (keys expected)
    (let ((sort-state (gethash :process-sort-state
                               (%table-session-states (%open-display-session keys)))))
      (cl-weave:expect
       (list (ntop.process.domain:process-sort-state-key sort-state)
             (ntop.process.domain:process-sort-state-order sort-state))
       :to-equal expected))))

(defun %sort-list-quit-actions (session)
  "Return the quit actions that q sends from SESSION."
  (let ((state (%table-session-state session))
        (actions nil))
    (ntop.app.application:dispatch-application-input
     (ntop.app.application:make-application-keymap-state)
     (ntop.ui:make-input-meaning :kind :key :key "q")
     (ntop.app.application::%input-context-for-state
      state (%table-session-config session))
     (lambda (action) (push (ntop.app.domain:app-action-kind action) actions))
     (constantly nil)
     :now 100d0)
    (remove :quit actions :test-not #'eq)))

(cl-weave:describe "Wheel and q over the sort list and help"
  (cl-weave:it-each
      (("wheel-down" 3) ("wheel-up" 1))
      "moves the sort choice and leaves the process row on ~A"
      (gesture expected)
    (let ((session (%sort-list-session "s")))
      (%table-session-mouse session gesture 1 1)
      (cl-weave:expect (%panel-session-list-index session) :to-equal expected)
      (cl-weave:expect (%table-session-index session :process) :to-equal 0)))
  (cl-weave:it-each (("s") ("?"))
      "quits with q after ~A"
      (key)
    (cl-weave:expect (%sort-list-quit-actions (%sort-list-session key))
                     :to-equal '(:quit))))

(defun %paged-sort-list-session (&rest keys)
  "Open every column's sort list beside a short table and press KEYS."
  (let ((session (%open-table-session
                  :process :columns 200 :rows 14
                  :config (ntop.shared.application:make-application-config
                           :theme :default :process-default-grouped-p nil))))
    (apply #'%table-session-press session "s" keys)))

(cl-weave:describe "Paging the process sort list"
  (cl-weave:it "moves by the rows the process table shows, or half of them"
    (let ((page (length (%table-session-areas-in
                         (%paged-sort-list-session) :process :select-row)))
          (last-index (%panel-session-list-index
                       (%paged-sort-list-session "End"))))
      (cl-weave:expect (< 1 page last-index) :to-be t)
      (cl-weave:expect
       (loop for keys in '(("Home" "PageDown") ("Home" "Ctrl+D")
                           ("End" "PageUp") ("End" "Ctrl+U"))
             collect (%panel-session-list-index
                      (apply #'%paged-sort-list-session keys)))
       :to-equal (list page (floor page 2)
                       (- last-index page) (- last-index (floor page 2)))))))
