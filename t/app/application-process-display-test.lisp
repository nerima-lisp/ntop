(in-package #:ntop.test)

(cl-weave:describe "Process display keys"
  (cl-weave:it "switches memory between percent and bytes with %"
    (let ((session (%open-display-session '())))
      (cl-weave:expect (%display-shown session "Mem%" "1MiB") :to-equal '(t nil))
      (%table-session-press session "%")
      (cl-weave:expect (%display-shown session "Mem%" "1MiB") :to-equal '(nil t))
      (%table-session-press session "%")
      (cl-weave:expect (%display-shown session "Mem%" "1MiB") :to-equal '(t nil))))
  (cl-weave:it "groups rows by name with Tab and hides user and state"
    (let ((session (%open-display-session '("Tab"))))
      (cl-weave:expect (%display-shown session "Count" "PID" "User" "State")
                       :to-equal '(t nil nil nil))
      (%table-session-press session "Tab")
      (cl-weave:expect (%display-shown session "Count" "PID" "User" "State")
                       :to-equal '(nil t t t))))
  (cl-weave:it "shows commands with P and searches them"
    (let ((session (%open-display-session '("P"))))
      (cl-weave:expect (%display-shown session "Command" "/bin/twin --flag")
                       :to-equal '(t t))
      (%table-session-press session "/" "f" "l" "a" "g")
      (cl-weave:expect (%display-shows-p session "/bin/twin --flag") :to-be t)
      (%table-session-press session "Escape" "P")
      (cl-weave:expect (%display-shown session "Command" "twin")
                       :to-equal '(nil nil))))
  (cl-weave:it-each (("t") ("F5"))
      "opens and closes the tree with ~A"
      (key)
    (let ((session (%open-display-session (list key))))
      (cl-weave:expect (%display-shows-p session "├─ childa") :to-be t)
      (%table-session-press session "Tab")
      (cl-weave:expect (%display-shows-p session "├─ childa") :to-be t)
      (%table-session-press session key)
      (cl-weave:expect (%display-shows-p session "├─ childa") :to-be nil)))
  (cl-weave:it "ignores the tree key while rows are grouped"
    (cl-weave:expect
     (%display-shown (%open-display-session '("Tab" "t")) "Count" "├─")
     :to-equal '(t nil)))
  (cl-weave:it-each
      ((("+") nil) (("-") nil) (("Space") nil) (("Space" "Space") t)
       (("Left") nil) (("Left" "Left") nil) (("Left" "Right") t)
       (("Right") t) (("Alt+h") nil) (("Alt+h" "Alt+l") t))
      "branch keys ~S leave the children shown: ~A"
      (keys shown-p)
    (let ((session (%open-display-session (cons "t" keys))))
      (cl-weave:expect (%display-shows-p session "childa") :to-be shown-p)
      (cl-weave:expect
       (ntop.app.domain:app-state-selected-widget (%table-session-state session))
       :to-be :process)))
  (cl-weave:it "toggles a branch by clicking the selected row"
    (let ((session (%open-display-session '("t" "j"))))
      (%table-session-click session :process :select-row 0)
      (cl-weave:expect (%display-shows-p session "childa") :to-be t)
      (%table-session-click session :process :select-row 0)
      (cl-weave:expect (%display-shows-p session "childa") :to-be nil)))
  (cl-weave:it "keeps the closed last branch closed when the space below is clicked"
    (let ((session (%open-display-session '())))
      (%display-session-collect
       session 5d0
       (list (%display-process 10 1 "alone" :ps-fallback-cpu-percent 50d0)
             (%display-process 20 1 "closed" :ps-fallback-cpu-percent 10d0)
             (%display-process 21 20 "inside" :ps-fallback-cpu-percent 5d0)))
      (%table-session-press session "t" "g" "j" "Space")
      (cl-weave:expect (%display-shown session "closed" "inside") :to-equal '(t nil))
      (cl-weave:expect (%table-session-index session :process) :to-equal 1)
      (%table-session-click session :process :select-last-row 1)
      (cl-weave:expect (%display-shows-p session "inside") :to-be nil)
      (cl-weave:expect (%table-session-index session :process) :to-equal 1)))
  (cl-weave:it "targets only the parent of a closed branch"
    (cl-weave:expect
     (%display-session-targets (%open-display-session '("t" "Space")))
     :to-equal '(10))))

(cl-weave:describe "Process search with groups"
  (cl-weave:it "filters processes before it groups them"
    (let ((session
            (%open-display-session
             '("Tab" "/" "p" "i" "d" "=" "2" "0" "Escape" "g"))))
      (cl-weave:expect (%display-shown session "twin" "parent") :to-equal '(t nil))
      (cl-weave:expect (%display-session-targets session) :to-equal '(20))))
  (cl-weave:it "shows every process while the query is invalid"
    (let ((session (%open-display-session '("/" "c" "p" "u" ">" "4" "5"))))
      (cl-weave:expect (%display-shown session "parent" "twin") :to-equal '(t nil))
      (%table-session-press session "x")
      (cl-weave:expect (%display-shown session "parent" "twin" "Invalid query")
                       :to-equal '(t t t))))
  (cl-weave:it-each (("Home") ("End") ("Tab"))
      "~A types nothing in the search box"
      (key)
    (let ((session (%open-display-session (list "/" "p" key))))
      (cl-weave:expect (%panel-session-query session) :to-equal "p"))))

(defun %display-session-process-rate (session)
  (and (%display-shows-p session "KB/s") t))

(cl-weave:describe "Process table without rows"
  (cl-weave:it "keeps the header when a search matches nothing"
    (let ((session (%open-display-session '("/" "z" "z"))))
      (cl-weave:expect (%display-shown session "Name(n)" "CPU%(c)" "parent" "No data")
                       :to-equal '(t t nil nil))))
  (cl-weave:it "says No data until the first processes arrive"
    (let ((session (%open-table-session :process :count 0)))
      (cl-weave:expect (%display-shown session "Name(n)" "No data")
                       :to-equal '(nil t)))))

(cl-weave:describe "Process table while it stays in place"
  (cl-weave:it "keeps read and write rates while updates are frozen"
    (let ((session (%open-display-session '())))
      (flet ((collect (time bytes)
               (%display-session-collect
                session time
                (list (%display-process 10 1 "parent" :read-bytes bytes
                                                      :write-bytes bytes)))))
        (collect 5d0 0)
        (collect 6d0 2048)
        (cl-weave:expect (%display-session-process-rate session) :to-be t)
        (%table-session-press session "f")
        (cl-weave:expect (%display-session-process-rate session) :to-be t)
        (collect 7d0 2048)
        (collect 8d0 2048)
        (cl-weave:expect (%display-session-process-rate session) :to-be t))))
  (cl-weave:it "stops process ages while updates are frozen"
    (let ((session (%open-display-session '())))
      (flet ((row-at (unix-time)
               (%render-table-session session unix-time)
               (cl-tty-kit:screen-row-string
                (%table-session-screen session)
                (nth-value 1 (%table-session-find-text session :process "aged")))))
        (%display-session-collect
         session 5d0
         (list (%display-process 10 1 "aged" :start-time-unix-seconds 1000)))
        (let ((shown (row-at 1010)))
          (%table-session-press session "f")
          (cl-weave:expect (row-at 1020) :to-equal shown)
          (%table-session-press session "f")
          (cl-weave:expect (equal (row-at 1020) shown) :to-be nil)))))
  (cl-weave:it "keeps column positions when a search removes the long names"
    (let ((session (%open-display-session '())))
      (flet ((column ()
               (nth-value 0 (%table-session-find-text session :process "CPU%")))
             (collect (time)
               (%display-session-collect
                session time
                (list (%display-process 10 1 "a-process-with-a-long-name")
                      (%display-process 20 1 "zz")))))
        (collect 5d0)
        (%table-session-press session "/")
        (let ((before (column)))
          (%table-session-press session "z" "z")
          (cl-weave:expect (%display-shows-p session "a-process") :to-be nil)
          (cl-weave:expect (column) :to-equal before)
          (collect 6d0)
          (cl-weave:expect (column) :to-equal before)))))
  (cl-weave:it-each (("?") ("Delete"))
      "fits the columns again once the dialog of ~A closes"
      (key)
    (let ((session (%open-display-session '())))
      (flet ((column ()
               (nth-value 0 (%table-session-find-text session :process "CPU%")))
             (collect (time name)
               (%display-session-collect
                session time (list (%display-process 10 1 name)))))
        (collect 5d0 "zz")
        (%table-session-press session "l" "h")
        (let ((before (column)))
          (collect 6d0 "a-process-with-a-long-name")
          (cl-weave:expect (column) :to-equal before)
          (%table-session-press session key)
          (cl-weave:expect
           (null (ntop.app.domain:app-state-active-dialog
                  (%table-session-state session)))
           :to-be nil)
          (%table-session-press session "Escape")
          (cl-weave:expect (< before (column)) :to-be t))))))

(defun %process-header-row (session)
  (cl-tty-kit:screen-row-string
   (%table-session-screen session)
   (nth-value 1 (%table-session-find-text session :process "PID"))))

(cl-weave:describe "Process columns when the terminal is resized"
  (cl-weave:it "fits the columns again when the terminal gets narrower"
    (let ((session (%open-table-session :process :columns 160)))
      (setf (%table-session-columns session) 80)
      (%render-table-session session)
      (cl-weave:expect
       (%process-header-row session)
       :to-equal (%process-header-row
                  (%open-table-session :process :columns 80))))))

(defun %display-usage-snapshot (sampled-at cpu-time-ns)
  (ntop.app.domain:make-collection-snapshot
   :sampled-at sampled-at
   :cpu-sample
   (ntop.cpu.domain:make-cpu-sample
    :sampled-at sampled-at
    :core-values (list (ntop.cpu.domain:make-cpu-core-value :core-index 0)
                       (ntop.cpu.domain:make-cpu-core-value :core-index 1))
    :average-usage-percent 25)
   :process-sample
   (ntop.process.domain:make-process-sample
    :sampled-at sampled-at
    :processes (list (%display-process 10 1 "busy" :cpu-time-ns cpu-time-ns)))))

(cl-weave:describe "Process CPU of the current usage"
  (cl-weave:it-each ((nil 20) (t 80))
      "with current usage ~S shows ~D percent"
      (current-usage-p expected)
    (multiple-value-bind (rows)
        (ntop.app.presentation::%screen-process-rows
         (%display-usage-snapshot 2d0 400000000)
         (ntop.app.domain:make-app-state)
         (ntop.shared.application:make-application-config
          :current-usage-p current-usage-p :process-default-grouped-p nil)
         (ntop.process.domain:make-process-sort-state
          :key :pid :order :ascending :memory-mode :percent)
         (list :previous-sample
               (ntop.app.domain:collection-snapshot-process-sample
                (%display-usage-snapshot 1d0 0))))
      (cl-weave:expect
       (round (ntop.process.domain:process-row-cpu-percent (first rows)))
       :to-be expected))))

(defun %open-kernel-thread-session (hide-p)
  (let ((session
          (%open-table-session
           :process
           :count 1
           :config (ntop.shared.application:make-application-config
                    :theme :default :process-default-grouped-p nil
                    :process-hide-kernel-threads-p hide-p))))
    (%display-session-collect
     session 4d0
     (list (%display-process 2 0 "kthreadd" :kernel-thread-p t
                                            :ps-fallback-cpu-percent 90d0)
           (%display-process 30 1 "daemon" :kernel-thread-p nil)))
    (%table-session-press session "g")))

(cl-weave:describe "Kernel threads"
  (cl-weave:it-each ((t (nil t) (t t)) (nil (t t) (nil t)))
      "hidden at start ~S shows ~S and after z shows ~S"
      (hide-p before after)
    (let* ((*features* (cons :linux *features*))
           (session (%open-kernel-thread-session hide-p)))
      (cl-weave:expect (%display-shown session "kthreadd" "daemon")
                       :to-equal before)
      (%table-session-press session "z")
      (cl-weave:expect (%display-shown session "kthreadd" "daemon")
                       :to-equal after)))
  (cl-weave:it "does not target a hidden kernel thread"
    (let ((*features* (cons :linux *features*)))
      (cl-weave:expect
       (%display-session-targets (%open-kernel-thread-session t))
       :to-equal '(30))))
  (cl-weave:it "keeps every process outside Linux"
    (let* ((*features* (remove :linux *features*))
           (session (%open-kernel-thread-session t)))
      (%table-session-press session "z")
      (cl-weave:expect (%display-shown session "kthreadd" "daemon")
                       :to-equal '(t t)))))
