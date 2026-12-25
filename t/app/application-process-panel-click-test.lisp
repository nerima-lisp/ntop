(in-package #:ntop.test)

(defun %panel-session-query (session)
  (ntop.process.application:process-search-state-query
   (ntop.process.presentation:process-search-field-state-application-state
    (gethash :process-search (%table-session-states session)))))

(defun %panel-session-search-open-p (session)
  (and (%table-session-find-text session :process "> ") t))

(defun %panel-session-list-open-p (session)
  (and (%table-session-areas-in session :process :sort-choice) t))

(defun %panel-session-choice-highlighted-p (session key)
  (let ((rectangle
          (ntop.ui:clickable-area-rectangle
           (find key (%table-session-areas-in session :process :sort-choice)
                 :key #'ntop.ui:clickable-area-value))))
    (equal (cl-tty-kit:cell-style
            (cl-tty-kit:screen-cell (%table-session-screen session)
                                    (ntop.ui:rectangle-x rectangle)
                                    (ntop.ui:rectangle-y rectangle)))
           (ntop.ui:presentation-theme-style :default :selected-text))))

(defun %panel-session-list-index (session)
  (ntop.ui:table-state-selected-index
   (gethash :process-sort (%table-session-states session))))

(defun %panel-session-click-widget (session widget)
  (let ((rectangle (%table-session-widget-rectangle session widget)))
    (%table-session-mouse session "left-button-down"
                          (ntop.ui:rectangle-x rectangle)
                          (ntop.ui:rectangle-y rectangle))))

(defun %panel-session-click-search (session)
  (multiple-value-bind (x y) (%table-session-find-text session :process "> ")
    (%table-session-mouse session "left-button-down" x y)))

(defun %open-panel-session (keys &rest arguments)
  (let ((session (apply #'%open-table-session :process arguments)))
    (apply #'%table-session-press session keys)))

(cl-weave:describe "Click beside an open process panel"
  (cl-weave:it-each
      ((:disks :disks) (:temperature :temperature) (:cpu-legend :cpu)
       (:process :process))
      "moves the keys from the search box to the clicked ~A row"
      (widget selected-widget)
    (let ((session (%open-panel-session '("/" "p"))))
      (%table-session-click session widget :select-row 3)
      (cl-weave:expect (%table-session-focus-id session)
                       :to-equal (list selected-widget widget))
      (cl-weave:expect (%table-session-index session widget) :to-equal 3)
      (%table-session-press session "j" "x")
      (cl-weave:expect (%table-session-index session widget) :to-equal 4)
      (cl-weave:expect (%panel-session-query session) :to-equal "p")
      (cl-weave:expect (%panel-session-search-open-p session) :to-be t)))
  (cl-weave:it-each
      ((:disks :disks) (:temperature :temperature) (:cpu-legend :cpu)
       (:process :process))
      "moves the keys from the sort list to the clicked ~A row"
      (widget selected-widget)
    (let* ((session (%open-panel-session '("s")))
           (index (%panel-session-list-index session)))
      (%table-session-click session widget :select-row 3)
      (cl-weave:expect (%table-session-focus-id session)
                       :to-equal (list selected-widget widget))
      (cl-weave:expect (%table-session-index session widget) :to-equal 3)
      (%table-session-press session "j" "Enter")
      (cl-weave:expect (%table-session-index session widget) :to-equal 4)
      (cl-weave:expect (%panel-session-list-index session) :to-equal index)
      (cl-weave:expect (%panel-session-list-open-p session) :to-be t)))
  (cl-weave:it-each
      (("/") ("s"))
      "focuses a graph clicked after ~A"
      (key)
    (let ((session (%open-panel-session (list key))))
      (%panel-session-click-widget session :network)
      (cl-weave:expect (%table-session-focus-id session)
                       :to-equal '(:network :network))
      (cl-weave:expect
       (ntop.app.domain:app-state-active-dialog (%table-session-state session))
       :to-be nil)))
  (cl-weave:it-each
      (("/") ("s"))
      "sorts Disks when its header is clicked after ~A"
      (key)
    (let ((session (%open-panel-session (list key))))
      (%table-session-click session :disks :sort-column :total)
      (cl-weave:expect
       (%table-session-sorted-p session :disks "Total(t)▼" "disk39") :to-be t)))
  (cl-weave:it "returns the keys to the search box when it is clicked"
    (let ((session (%open-panel-session '("/" "p"))))
      (%table-session-click session :disks :select-row 1)
      (%panel-session-click-search session)
      (%table-session-press session "r")
      (cl-weave:expect (%panel-session-query session) :to-equal "pr")
      (cl-weave:expect (%table-session-index session :disks) :to-equal 1)
      (cl-weave:expect (%table-session-focus-id session)
                       :to-equal '(:process :process))
      (%table-session-click session :process :select-row 1)
      (%table-session-press session "/" "o")
      (cl-weave:expect (%panel-session-query session) :to-equal "pro")))
  (cl-weave:it "selects the clicked sort choice and applies it with Enter"
    (let ((session (%open-panel-session '("s"))))
      (%table-session-click session :process :sort-choice :memory)
      (cl-weave:expect (%panel-session-list-open-p session) :to-be t)
      (%table-session-click session :disks :select-row 1)
      (%table-session-click session :process :sort-choice :pid)
      (cl-weave:expect (%panel-session-list-index session) :to-equal 0)
      (%table-session-press session "Enter")
      (cl-weave:expect (%panel-session-list-open-p session) :to-be nil)
      (cl-weave:expect
       (not (null (%table-session-find-text session :process "PID(p)▲")))
       :to-be t)))
  (cl-weave:it-each
      ((nil :left) (nil :right) (t :left) (t :right))
      "selects the row beside the clicked borders of the sort list and the table, basic ~A, ~A"
      (basic-p side)
    (let ((session (%open-panel-session '("s") :basic-p basic-p
                                               :columns 80 :rows 24)))
      (flet ((click-border (left right action value)
               (%table-session-mouse
                session "left-button-down"
                (if (eq side :left) left right)
                (ntop.ui:rectangle-y
                 (ntop.ui:clickable-area-rectangle
                  (find value (%table-session-areas-in session :process action)
                        :key #'ntop.ui:clickable-area-value))))))
        (click-border 11 79 :select-row 2)
        (cl-weave:expect (%table-session-index session :process) :to-equal 2)
        (cl-weave:expect (%panel-session-list-index session) :to-equal 2)
        (cl-weave:expect
         (ntop.app.domain:app-state-active-dialog (%table-session-state session))
         :to-be nil)
        (click-border 0 10 :sort-choice :pid)
        (cl-weave:expect (%panel-session-list-index session) :to-equal 0)
        (cl-weave:expect (%table-session-index session :process) :to-equal 2)
        (cl-weave:expect
         (ntop.app.domain:app-state-active-dialog (%table-session-state session))
         :to-be :process-sort))))
  (cl-weave:it-each ((nil 2) (t 3))
      "selects the last sort choice when the space below is clicked, basic ~A"
      (basic-p border-index)
    (flet ((index-after-click (below-top)
             (let* ((session (%open-panel-session '("s") :basic-p basic-p))
                    (area (ntop.ui:clickable-area-rectangle
                           (first (%table-session-areas-in
                                   session :process :sort-choice-below)))))
               (%table-session-mouse
                session "left-button-down"
                (ntop.ui:rectangle-x area)
                (+ (ntop.ui:rectangle-y area)
                   (funcall below-top (ntop.ui:rectangle-height area))))
               (cl-weave:expect (%panel-session-list-open-p session) :to-be t)
               (%panel-session-list-index session))))
      (cl-weave:expect (index-after-click (constantly 0)) :to-equal 3)
      (cl-weave:expect (index-after-click #'1-) :to-equal 3)
      (cl-weave:expect (index-after-click #'identity) :to-equal border-index)))
  (cl-weave:it-each
      ((t 20 0 2 3) (t 20 2 2 4) (t 21 0 3 4) (t 22 0 4 5) (t 23 0 5 5)
       (nil 14 0 4 0))
      "clicks the border below a cut sort list, basic ~A, ~A rows, ~A moves down"
      (basic-p rows moves shown index)
    (let* ((config (%wp12b-screen-config))
           (session
             (progn
               (setf (ntop.shared.application:application-config-process-columns
                      config)
                     '(:pid-or-count :name-or-command :cpu :memory :user :state))
               (%open-panel-session
                (list* "s" "Home" (make-list moves :initial-element "j"))
                :basic-p basic-p :rows rows :config config)))
           (pane (%table-session-widget-rectangle session :process)))
      (cl-weave:expect
       (length (%table-session-areas-in session :process :sort-choice))
       :to-equal shown)
      (cl-weave:expect (%panel-session-list-index session) :to-equal moves)
      (%table-session-mouse
       session "left-button-down"
       (1+ (ntop.ui:rectangle-x pane))
       (+ (ntop.ui:rectangle-y pane) (ntop.ui:rectangle-height pane) -1))
      (cl-weave:expect (%panel-session-list-open-p session) :to-be t)
      (cl-weave:expect (%panel-session-list-index session) :to-equal index)))
  (cl-weave:it-each
      (("/") ("s"))
      "closes the panel opened by ~A with Escape only from Processes"
      (key)
    (let ((session (%open-panel-session (list key))))
      (flet ((open-p ()
               (or (%panel-session-search-open-p session)
                   (%panel-session-list-open-p session))))
        (%table-session-click session :disks :select-row 1)
        (%table-session-press session "Escape")
        (cl-weave:expect (open-p) :to-be t)
        (%table-session-click session :process :select-row 1)
        (%table-session-press session "Escape")
        (cl-weave:expect (open-p) :to-be nil))))
  (cl-weave:it "keeps Processes expanded when Escape closes its panel"
    (let ((session (%open-panel-session '("e" "/"))))
      (%table-session-click session :process :select-row 1)
      (%table-session-press session "Escape")
      (cl-weave:expect (%panel-session-search-open-p session) :to-be nil)
      (cl-weave:expect
       (ntop.app.domain:app-state-expanded-p (%table-session-state session))
       :to-be t)
      (%table-session-press session "Escape")
      (cl-weave:expect
       (ntop.app.domain:app-state-expanded-p (%table-session-state session))
       :to-be nil)))
  (cl-weave:it "closes the sort list with s from the table"
    (let ((session (%open-panel-session '("s"))))
      (%table-session-click session :process :select-row 1)
      (%table-session-press session "s")
      (cl-weave:expect (%panel-session-list-open-p session) :to-be nil)
      (cl-weave:expect
       (ntop.app.domain:app-state-active-dialog (%table-session-state session))
       :to-be nil)))
  (cl-weave:it "keeps the search box and the sort list open together"
    (let ((session (%open-panel-session '("s" "/" "p"))))
      (flet ((both-open-p ()
               (and (%panel-session-search-open-p session)
                    (%panel-session-list-open-p session))))
        (%table-session-click session :process :sort-choice :memory)
        (cl-weave:expect (both-open-p) :to-be t)
        (%table-session-click session :disks :select-row 1)
        (cl-weave:expect (both-open-p) :to-be t)
        (%panel-session-click-search session)
        (%table-session-press session "r")
        (cl-weave:expect (both-open-p) :to-be t)
        (cl-weave:expect (%panel-session-query session) :to-equal "pr"))))
  (cl-weave:it-each
      (("/" nil) ("s" nil) ("/" t) ("s" t))
      "highlights and pages the clicked table after ~A, basic ~A"
      (key basic-p)
    (let ((session (%open-panel-session (list key) :basic-p basic-p)))
      (cl-weave:expect (%table-session-highlighted-p session :process "proc00")
                       :to-be nil)
      (%table-session-click session :process :select-row 0)
      (cl-weave:expect (%table-session-highlighted-p session :process "proc00")
                       :to-be t)
      (let ((visible
              (length (%table-session-areas-in session :process :select-row))))
        (cl-weave:expect (< 1 visible 40) :to-be t)
        (%table-session-press session "PageDown")
        (cl-weave:expect (%table-session-index session :process)
                         :to-equal visible))))
  (cl-weave:it "highlights only the box or list that takes the keys"
    (let ((session (%open-panel-session '("s"))))
      (cl-weave:expect (%panel-session-choice-highlighted-p session :cpu-percent)
                       :to-be t)
      (%table-session-click session :disks :select-row 1)
      (cl-weave:expect (%panel-session-choice-highlighted-p session :cpu-percent)
                       :to-be nil))
    (let ((session (%open-panel-session '("/"))))
      (flet ((prompt-style ()
               (multiple-value-bind (x y)
                   (%table-session-find-text session :process "> ")
                 (cl-tty-kit:cell-style
                  (cl-tty-kit:screen-cell (%table-session-screen session)
                                          x y)))))
        (cl-weave:expect
         (prompt-style)
         :to-equal (ntop.ui:presentation-theme-style :default :table-header))
        (%table-session-click session :disks :select-row 1)
        (cl-weave:expect
         (prompt-style)
         :to-equal (ntop.ui:presentation-theme-style :default :text)))))
  (cl-weave:it-each
      (("Enter") ("Escape"))
      "returns the keys to the table when ~A closes a clicked search box"
      (key)
    (let ((session (%open-panel-session '("/"))))
      (%table-session-click session :process :select-row 1)
      (%table-session-press session "s")
      (%panel-session-click-search session)
      (let ((index (%panel-session-list-index session)))
        (%table-session-press session key "j")
        (cl-weave:expect (%panel-session-search-open-p session) :to-be nil)
        (cl-weave:expect (%panel-session-list-open-p session) :to-be t)
        (cl-weave:expect (%panel-session-list-index session) :to-equal index)
        (cl-weave:expect (%table-session-index session :process) :to-equal 2))))
  (cl-weave:it "moves the keys from the search box to a clicked basic graph"
    (let ((session (%open-panel-session '("/" "p") :basic-p t)))
      (%panel-session-click-widget session :memory)
      (%table-session-press session "r")
      (cl-weave:expect (%panel-session-query session) :to-equal "p")
      (cl-weave:expect (%panel-session-search-open-p session) :to-be t))))
