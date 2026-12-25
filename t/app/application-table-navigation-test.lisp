(in-package #:ntop.test)

(cl-weave:describe "Table row navigation"
  (cl-weave:it-each
      ((:disks "disk02") (:temperature "sensor02") (:cpu-legend "CPU0")
       (:process "proc02"))
      "moves ~A to the third row after pressing j twice"
      (widget text)
    (let ((session (%open-table-session widget)))
      (%table-session-press session "j" "j")
      (cl-weave:expect (%table-session-index session widget) :to-equal 2)
      (cl-weave:expect (%table-session-highlighted-p session widget text)
                       :to-be t)
      (%table-session-press session "k")
      (cl-weave:expect (%table-session-index session widget) :to-equal 1)))
  (cl-weave:it-each
      ((:disks 39) (:temperature 39) (:cpu-legend 41) (:process 39))
      "moves ~A to its last and first rows"
      (widget last-index)
    (let ((session (%open-table-session widget)))
      (%table-session-press session "G")
      (cl-weave:expect (%table-session-index session widget)
                       :to-equal last-index)
      (cl-weave:expect
       (not (null (find last-index
                        (%table-session-areas-in session widget :select-row)
                        :key #'ntop.ui:clickable-area-value)))
       :to-be t)
      (%table-session-press session "Home")
      (cl-weave:expect (%table-session-index session widget) :to-equal 0)))
  (cl-weave:it-each
      ((:disks nil) (:temperature nil) (:cpu-legend nil) (:process nil)
       (:disks t) (:temperature t) (:process t))
      "pages ~A by its visible rows, basic ~A"
      (widget basic-p)
    (let* ((session (%open-table-session widget :basic-p basic-p))
           (visible (length (%table-session-areas-in session widget :select-row))))
      (cl-weave:expect (< 1 visible 40) :to-be t)
      (%table-session-press session "PageDown")
      (cl-weave:expect (%table-session-index session widget) :to-equal visible)
      (%table-session-press session "PageUp" "Ctrl+D")
      (cl-weave:expect (%table-session-index session widget)
                       :to-equal (floor visible 2))
      (%table-session-press session "Ctrl+U")
      (cl-weave:expect (%table-session-index session widget) :to-equal 0)))
  (cl-weave:it-each
      ((:disks) (:temperature) (:cpu-legend) (:process))
      "pages the expanded ~A by its visible rows"
      (widget)
    (let ((session (%open-table-session widget :count 90)))
      (%table-session-press session "e")
      (let ((visible
              (length (%table-session-areas-in session widget :select-row))))
        (cl-weave:expect (< 24 visible 90) :to-be t)
        (%table-session-press session "PageDown")
        (cl-weave:expect (%table-session-index session widget)
                         :to-equal visible))))
  (cl-weave:it-each
      (("+" (:cpu) :zoom :in) ("-" (:cpu) :zoom :out) ("=" (:cpu) :zoom :reset)
       ("[" (:cpu :cpu-legend) :history-scroll :backward)
       ("]" (:cpu :cpu-legend) :history-scroll :forward))
      "gives ~A to the CPU graph when the focus is in ~S"
      (key widgets kind value)
    (dolist (widget '(:cpu :cpu-legend))
      (let ((actions nil))
        (ntop.app.application:dispatch-application-input
         (ntop.app.application:make-application-keymap-state)
         (ntop.ui:make-input-meaning :kind :key :key key)
         (ntop.app.domain:make-input-context :selected-widget widget)
         (lambda (action) (push action actions))
         (constantly nil)
         :now 1d0)
        (cl-weave:expect
         (mapcar (lambda (action)
                   (list (ntop.app.domain:app-action-kind action)
                         (ntop.app.domain:app-action-value action)))
                 actions)
         :to-equal (when (member widget widgets)
                     (list (list kind value)))))))
  (cl-weave:it "pages by the rows left while updates are frozen"
    (let* ((session (%open-table-session :process))
           (before (length (%table-session-areas-in session :process :select-row))))
      (%table-session-press session "f")
      (let ((visible
              (length (%table-session-areas-in session :process :select-row))))
        (cl-weave:expect visible :to-equal (1- before))
        (%table-session-press session "PageDown")
        (cl-weave:expect (%table-session-index session :process)
                         :to-equal visible))))
  (cl-weave:it-each
      ((:cpu-legend) (:disks) (:temperature) (:process))
      "wheels ~A wherever the pointer is"
      (widget)
    (let ((session (%open-table-session widget))
          (other (if (eq widget :disks) :process :disks)))
      (let ((rectangle (%table-session-widget-rectangle session other)))
        (flet ((wheel (gesture)
                 (%table-session-mouse session gesture
                                       (1+ (ntop.ui:rectangle-x rectangle))
                                       (1+ (ntop.ui:rectangle-y rectangle)))))
          (wheel "wheel-down")
          (wheel "wheel-down")
          (wheel "wheel-up")))
      (cl-weave:expect (%table-session-index session widget) :to-equal 1)
      (cl-weave:expect (%table-session-index session other) :to-equal 0)))
  (cl-weave:it-each
      ((:disks :disks) (:temperature :temperature) (:cpu-legend :cpu)
       (:process :process))
      "focuses ~A and selects the clicked row"
      (widget selected-widget)
    (let ((session (%open-table-session :memory)))
      (%table-session-click session widget :select-row 3)
      (cl-weave:expect (%table-session-focus-id session)
                       :to-equal (list selected-widget widget))
      (cl-weave:expect (%table-session-index session widget) :to-equal 3)
      (%table-session-click session widget :select-row 1)
      (cl-weave:expect (%table-session-index session widget) :to-equal 1)))
  (cl-weave:it-each
      ((:disks nil) (:temperature nil) (:process nil)
       (:disks t) (:temperature t) (:process t))
      "focuses ~A and selects its last row when the space below is clicked, basic ~A"
      (widget basic-p)
    (let ((session (%open-table-session widget :count 3 :basic-p basic-p)))
      (%table-session-press session "j")
      (%table-session-focus session :memory)
      (let* ((rows (mapcar #'ntop.ui:clickable-area-rectangle
                           (%table-session-areas-in session widget :select-row)))
             (y (1+ (reduce #'max rows :key #'ntop.ui:rectangle-y)))
             (table (%table-session-widget-rectangle session widget)))
        (cl-weave:expect (length rows) :to-equal 3)
        (cl-weave:expect (< y (+ (ntop.ui:rectangle-y table)
                                 (ntop.ui:rectangle-height table)
                                 -1))
                         :to-be t)
        (%table-session-mouse session "left-button-down"
                              (1+ (ntop.ui:rectangle-x (first rows))) y))
      (cl-weave:expect (%table-session-focus-id session)
                       :to-equal (list widget widget))
      (cl-weave:expect (%table-session-index session widget) :to-equal 2)))
  (cl-weave:it-each
      ((:disks :disks 2) (:temperature :temperature 2) (:cpu-legend :cpu 4)
       (:process :process 2))
      "selects the last row of ~A anywhere below its rows"
      (widget selected-widget last-index)
    (dolist (side '(:left-border :middle :last-line))
      (let* ((session (%open-table-session :memory :count 3))
             (area (ntop.ui:clickable-area-rectangle
                    (first (%table-session-areas-in
                            session widget :select-last-row))))
             (left (ntop.ui:rectangle-x area))
             (top (ntop.ui:rectangle-y area)))
        (%table-session-mouse
         session "left-button-down"
         (if (and (eq side :left-border) (not (eq widget :cpu-legend)))
             (1- left)
             left)
         (if (eq side :last-line)
             (+ top (ntop.ui:rectangle-height area) -1)
             top))
        (cl-weave:expect (%table-session-focus-id session)
                         :to-equal (list selected-widget widget))
        (cl-weave:expect (%table-session-index session widget)
                         :to-equal last-index))))
  (cl-weave:it "selects nothing below the header of an empty table"
    (let ((session (%open-table-session :process :count 0)))
      (cl-weave:expect
       (%table-session-areas-in session :process :select-last-row)
       :to-equal nil)))
  (cl-weave:it-each
      ((:disks) (:temperature) (:process))
      "selects the clicked row of ~A in basic mode"
      (widget)
    (let ((session (%open-table-session widget :basic-p t)))
      (%table-session-click session widget :select-row 3)
      (cl-weave:expect (%table-session-index session widget) :to-equal 3)
      (%table-session-press session "j")
      (cl-weave:expect (%table-session-index session widget) :to-equal 4)))
  (cl-weave:it "focuses a clicked basic graph and keeps the shown table"
    (let ((session (%open-table-session :disks :basic-p t)))
      (let ((rectangle (%table-session-widget-rectangle session :memory)))
        (%table-session-mouse session "left-button-down"
                              (ntop.ui:rectangle-x rectangle)
                              (ntop.ui:rectangle-y rectangle)))
      (cl-weave:expect (%table-session-focus-id session)
                       :to-equal '(:memory :memory))
      (cl-weave:expect
       (ntop.app.presentation:screen-basic-table-selection
        (%table-session-state session))
       :to-be :disks)))
  (cl-weave:it "keeps the row of every other table"
    (let ((session (%open-table-session :disks)))
      (%table-session-press session "j")
      (%table-session-focus session :temperature)
      (%table-session-press session "j" "j")
      (%table-session-focus session :cpu-legend)
      (%table-session-press session "j" "j" "j")
      (cl-weave:expect
       (mapcar (lambda (widget) (%table-session-index session widget))
               '(:disks :temperature :cpu-legend :process))
       :to-equal '(1 2 3 0))))
  (cl-weave:it-each
      ((:disks 2) (:temperature 2) (:cpu-legend 4))
      "clamps ~A to its last row when rows disappear"
      (widget last-index)
    (let ((session (%open-table-session widget)))
      (%table-session-press session "G")
      (%table-session-collect session 3)
      (cl-weave:expect (%table-session-index session widget)
                       :to-equal last-index)
      (%table-session-press session "k")
      (cl-weave:expect (%table-session-index session widget)
                       :to-equal (1- last-index))))
  (cl-weave:it-each
      ((:cpu-legend 80) (:cpu-legend 180) (:disks 80) (:temperature 80)
       (:process 80))
      "selects the clicked ~A row from its side borders at ~A columns as btm does"
      (widget columns)
    (dolist (side '(:left :right))
      (let* ((session (%open-table-session widget :columns columns :rows 24))
             (outer (%table-session-widget-rectangle session widget))
             (row (second (sort (mapcar (lambda (area)
                                          (ntop.ui:rectangle-y
                                           (ntop.ui:clickable-area-rectangle area)))
                                        (%table-session-areas-in
                                         session widget :select-row))
                                #'<))))
        (%table-session-mouse
         session "left-button-down"
         (+ (ntop.ui:rectangle-x outer)
            (if (eq side :left) 0 (1- (ntop.ui:rectangle-width outer))))
         row)
        (cl-weave:expect (%table-session-index session widget) :to-equal 1))))
  (cl-weave:it "keeps the focus on the expanded CPU graph clicked beside its list"
    (let ((session (%open-table-session :cpu :columns 80 :rows 24)))
      (%table-session-press session "e")
      (%table-session-mouse
       session "left-button-down"
       (1- (ntop.ui:rectangle-x
            (%table-session-widget-rectangle session :cpu-legend)))
       3)
      (cl-weave:expect (%table-session-focus-id session) :to-equal '(:cpu :cpu))
      (cl-weave:expect (%table-session-index session :cpu-legend) :to-equal 0)))
  (cl-weave:it "selects a row of the expanded CPU list and pages by its height"
    (let ((session (%open-table-session :cpu :columns 100 :rows 30)))
      (%table-session-press session "e")
      (%table-session-click session :cpu-legend :select-row 3)
      (cl-weave:expect (%table-session-focus-id session)
                       :to-equal '(:cpu :cpu-legend))
      (cl-weave:expect (%table-session-index session :cpu-legend) :to-equal 3)
      (%table-session-press session "Home" "PageDown")
      (cl-weave:expect (%table-session-index session :cpu-legend) :to-equal 27)))
  (cl-weave:it "leaves the CPU list alone while its graph has the focus"
    (let ((session (%open-table-session :cpu)))
      (%table-session-press session "j" "G" "PageDown")
      (cl-weave:expect (%table-session-index session :cpu-legend) :to-equal 0)
      (cl-weave:expect (%table-session-focus-id session) :to-equal '(:cpu :cpu))))
  (cl-weave:it-each
      ((:cpu) (:cpu-legend) (:disks))
      "keeps the CPU list row when the wheel turns over ~A while the graph has the focus"
      (pointer)
    (let ((session (%open-table-session :cpu-legend)))
      (%table-session-press session "j" "j")
      (cl-weave:expect (%table-session-index session :cpu-legend) :to-equal 2)
      (%table-session-focus session :cpu)
      (let* ((area (first (%table-session-areas-in session :cpu-legend :select-row)))
             (rectangle
               (if (eq pointer :cpu-legend)
                   (ntop.ui:clickable-area-rectangle area)
                   (%table-session-widget-rectangle session pointer))))
        (dolist (gesture '("wheel-down" "wheel-up" "wheel-up"))
          (%table-session-mouse session gesture
                                (1+ (ntop.ui:rectangle-x rectangle))
                                (1+ (ntop.ui:rectangle-y rectangle)))
          (cl-weave:expect (%table-session-index session :cpu-legend)
                           :to-equal 2)))
      (cl-weave:expect (%table-session-index session :disks) :to-equal 0)))
  (cl-weave:it-each
      ((:disks ("v") :disk-io-graph)
       (:temperature ("v") :temperature-graph)
       (:temperature ("v" "v") :battery))
      "ignores row keys while ~A, after ~S, shows ~A"
      (widget keys view)
    (let ((session (%open-table-session widget)))
      (apply #'%table-session-press session keys)
      (cl-weave:expect (gethash widget (%table-session-states session)) :to-be view)
      (%table-session-press session "j")
      (cl-weave:expect (%table-session-index session widget) :to-equal 0)))
  (cl-weave:it-each
      ((nil "L" "H") (t "H" "L"))
      "stops at the CPU list on its side, left list ~A"
      (left-p toward away)
    (let ((config (%wp12b-screen-config)))
      (setf (ntop.shared.application:application-config-cpu-left-legend-p config)
            left-p)
      (let ((session (%open-table-session :cpu :config config)))
        (%table-session-press session toward)
        (cl-weave:expect (%table-session-focus-id session)
                         :to-equal '(:cpu :cpu-legend))
        (%table-session-press session away)
        (cl-weave:expect (%table-session-focus-id session)
                         :to-equal '(:cpu :cpu)))))
  (cl-weave:it "passes through the CPU list in both directions at 80 columns"
    (let ((session (%open-table-session :cpu :columns 80 :rows 24)))
      (flet ((focus-after (key)
               (%table-session-press session key)
               (%table-session-focus-id session)))
        (cl-weave:expect (list (focus-after "L") (focus-after "L")
                               (focus-after "H") (focus-after "H"))
                         :to-equal '((:cpu :cpu-legend) (:memory :memory)
                                     (:cpu :cpu-legend) (:cpu :cpu)))))))
