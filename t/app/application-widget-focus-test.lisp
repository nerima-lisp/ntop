(in-package #:ntop.test)

(defun %focus-session (widget &rest arguments)
  (apply #'%open-table-session widget :count 6 arguments))

(defun %focus-session-place (session)
  "Return the widget or process panel of SESSION that takes the keys."
  (or (ntop.app.application::focused-process-panel (%table-session-state session))
      (second (%table-session-focus-id session))))

(defun %focus-after (session &rest keys)
  (%focus-session-place (apply #'%table-session-press session keys)))

(defun %basic-focus-session (widget)
  (let ((session (%focus-session :process :basic-p t :columns 80 :rows 24)))
    (%table-session-focus session widget)))

(defun %session-side-lines (session widget)
  "Return whether the left and right edges of WIDGET carry a line."
  (let* ((rectangle (%table-session-widget-rectangle session widget))
         (row (cl-tty-kit:screen-row-string (%table-session-screen session)
                                            (ntop.ui:rectangle-y rectangle)))
         (left (ntop.ui:rectangle-x rectangle)))
    (mapcar (lambda (x) (char= (char row x) #\│))
            (list left (+ left (ntop.ui:rectangle-width rectangle) -1)))))

(defun %session-highlighted-border-p (session x y)
  (equal (cl-tty-kit:cell-style
          (cl-tty-kit:screen-cell (%table-session-screen session) x y))
         (ntop.ui:presentation-theme-style :default :highlighted-border)))

(cl-weave:describe "Moving the focus like btm 0.15.0"
  (cl-weave:it-each
      ((:cpu "Ctrl+Right" :cpu-legend) (:cpu "Ctrl+Down" :network)
       (:cpu "Ctrl+Left" :cpu) (:cpu "Ctrl+Up" :cpu)
       (:cpu-legend "Ctrl+Left" :cpu) (:cpu-legend "Ctrl+Right" :memory)
       (:cpu-legend "Ctrl+Down" :disks)
       (:memory "Ctrl+Left" :cpu-legend) (:memory "Ctrl+Down" :temperature)
       (:network "Ctrl+Up" :cpu) (:network "Ctrl+Right" :disks)
       (:network "Ctrl+Down" :process)
       (:disks "Ctrl+Left" :network) (:disks "Ctrl+Up" :cpu)
       (:disks "Ctrl+Right" :temperature) (:disks "Ctrl+Down" :process)
       (:temperature "Ctrl+Left" :disks) (:temperature "Ctrl+Up" :memory)
       (:temperature "Ctrl+Down" :process)
       (:process "Ctrl+Up" :disks) (:process "Ctrl+Left" :process)
       (:process "Ctrl+Right" :process) (:process "Ctrl+Down" :process))
      "moves from ~A with ~A to ~A"
      (widget key expected)
    (cl-weave:expect (%focus-after (%focus-session widget) key) :to-be expected))
  (cl-weave:it-each
      ((:network ("J") :process-sort) (:disks ("J") :process)
       (:process ("H") :process-sort) (:process ("H" "L") :process)
       (:process ("H" "K") :network))
      "moves from ~A with ~S while the sort list is open"
      (widget keys expected)
    (let ((session (%focus-session :process)))
      (%table-session-press session "s")
      (%panel-session-click-widget session widget)
      (cl-weave:expect (apply #'%focus-after session keys) :to-be expected)))
  (cl-weave:it "enters the open search box below Processes"
    (let ((session (%focus-session :process)))
      (%table-session-press session "/")
      (%table-session-click session :process :select-row 1)
      (cl-weave:expect (%focus-after session "J") :to-be :process-search)))
  (cl-weave:it-each
      ((("/" "p") "Ctrl+Up" :process) (("/" "p") "Shift+Up" :process)
       (("/" "p") "Ctrl+Left" :process-search)
       (("/" "p") "Ctrl+Right" :process-search)
       (("/" "p") "Ctrl+Down" :process-search)
       (("s" "/" "p") "Ctrl+Up" :process) (("e" "/" "p") "Ctrl+Up" :process))
      "leaves the search box opened by ~S with ~A for ~A"
      (keys move expected)
    (let ((session (apply #'%table-session-press
                          (%focus-session :process) keys)))
      (cl-weave:expect (%focus-after session move) :to-be expected)
      (cl-weave:expect (%panel-session-search-open-p session) :to-be t)
      (cl-weave:expect (%panel-session-query session) :to-equal "p")))
  (cl-weave:it "types the letters of the widget moves in the search box"
    (let ((session (%focus-session :process)))
      (%table-session-press session "/" "H" "J" "K" "L" "Left" "A")
      (cl-weave:expect (%panel-session-query session) :to-equal "HJKAL")))
  (cl-weave:it-each
      ((:cpu ("L") :cpu-legend) (:cpu ("L" "H") :cpu) (:cpu ("J") :cpu)
       (:memory ("H") :memory) (:network ("L") :network)
       (:process ("s" "L") :process) (:process ("s" "L" "H") :process-sort)
       (:process ("K") :process))
      "stays inside an expanded ~A with ~S"
      (widget keys expected)
    (cl-weave:expect
     (apply #'%focus-after (%focus-session widget) "e" keys) :to-be expected))
  (cl-weave:it "highlights Processes and the sort list together when expanded"
    (dolist (keys '(("e" "s") ("e" "s" "L")))
      (let* ((session (apply #'%table-session-press (%focus-session :process) keys))
             (rectangle (%table-session-widget-rectangle session :process)))
        (cl-weave:expect
         (loop for x in (list (ntop.ui:rectangle-x rectangle)
                              (+ (ntop.ui:rectangle-x rectangle)
                                 (ntop.ui:rectangle-width rectangle) -1))
               collect (%session-highlighted-border-p
                        session x (ntop.ui:rectangle-y rectangle)))
         :to-equal '(t t))))))

(cl-weave:describe "Moving the focus in basic mode like btm 0.15.0"
  (cl-weave:it-each
      ((:process ("Ctrl+Up") :memory) (:disks ("Ctrl+Up") :memory)
       (:temperature ("Ctrl+Up") :memory)
       (:process ("K" "K") :cpu) (:process ("K" "L") :network)
       (:process ("K" "L" "K") :cpu) (:process ("K" "L" "H") :memory)
       (:process ("K" "J") :process) (:process ("K" "L" "J") :process)
       (:cpu ("J") :memory) (:cpu ("L") :cpu) (:cpu ("H") :cpu)
       (:network ("L") :network))
      "moves from ~A with ~S to ~A"
      (widget keys expected)
    (cl-weave:expect
     (apply #'%focus-after (%basic-focus-session widget) keys) :to-be expected))
  (cl-weave:it-each
      ((:cpu (t t) (nil nil) (nil nil))
       (:memory (nil nil) (t t) (nil nil))
       (:network (nil nil) (nil nil) (t t)))
      "draws side lines around ~A only"
      (widget cpu memory network)
    (let ((session (%basic-focus-session widget)))
      (cl-weave:expect
       (loop for each in '(:cpu :memory :network)
             collect (%session-side-lines session each))
       :to-equal (list cpu memory network))))
  (cl-weave:it "keeps the row and ignores the table keys away from the table"
    (let ((session (%basic-focus-session :cpu)))
      (%table-session-press session "j" "s" "/")
      (cl-weave:expect (%table-session-index session :process) :to-equal 0)
      (cl-weave:expect (%focus-session-place session) :to-be :cpu)))
  (cl-weave:it-each
      (("Ctrl+Left" :disks) ("Ctrl+Right" :temperature)
       ("Ctrl+Up" :process) ("Ctrl+Down" :process-search))
      "leaves the search box with ~A for ~A"
      (key expected)
    (let ((session (%basic-focus-session :process)))
      (%table-session-press session "/" "p")
      (cl-weave:expect (%focus-after session key) :to-be expected)))
  (cl-weave:it "focuses a clicked meter"
    (let ((session (%basic-focus-session :process)))
      (%panel-session-click-widget session :network)
      (cl-weave:expect (%focus-session-place session) :to-be :network)))
  (cl-weave:it-each
      (("Temperature ►" :temperature) ("◄ Disks" :disks))
      "shows the table named by the clicked ~A"
      (text table)
    (let ((session (%basic-focus-session :cpu)))
      (loop for y below 24
            for x = (search text (cl-tty-kit:screen-row-string
                                  (%table-session-screen session) y))
            when x
              do (%table-session-mouse session "left-button-down" x y)
                 (return))
      (cl-weave:expect
       (ntop.app.presentation::%screen-basic-table-selection
        (%table-session-state session))
       :to-be table)
      (cl-weave:expect (%focus-session-place session) :to-be table)))
  (cl-weave:it "passes Battery between Disks and Temperature"
    (let ((session (%focus-session
                    :process :basic-p t :columns 80 :rows 24
                    :config (ntop.shared.application:make-application-config
                             :theme :default :basic-p t :battery-p t))))
      (cl-weave:expect
       (loop repeat 4 collect (%focus-after session "H"))
       :to-equal '(:disks :battery :temperature :process))))
  (cl-weave:it-each
      (("H" :temperature) ("L" :disks))
      "moves with ~A from the battery named at startup, not from Processes, to ~A"
      (key expected)
    (let* ((config (ntop.shared.application:make-application-config
                    :theme :default :basic-p t :battery-p t
                    :default-widget-type :battery))
           (session (%focus-session :process :basic-p t :columns 80 :rows 24
                                             :config config)))
      (setf (%table-session-state session)
            (ntop.app.infrastructure::%startup-app-state config))
      (cl-weave:expect
       (ntop.app.presentation::%screen-basic-table-selection
        (%table-session-state session))
       :to-be :process)
      (cl-weave:expect (%focus-after session key) :to-be expected)
      (cl-weave:expect
       (ntop.app.presentation::%screen-basic-table-selection
        (%table-session-state session))
       :to-be expected)))
  (cl-weave:it "steps from the shown table when an arrow is clicked at a battery startup"
    (let* ((config (ntop.shared.application:make-application-config
                    :theme :default :basic-p t :battery-p t
                    :default-widget-type :battery))
           (session (%focus-session :process :basic-p t :columns 80 :rows 24
                                             :config config)))
      (setf (%table-session-state session)
            (ntop.app.infrastructure::%startup-app-state config))
      (%session-click-area (%render-table-session session) :basic-table-arrow 1)
      (cl-weave:expect (%focus-session-place session) :to-be :temperature)))
  (cl-weave:it "gives the arrow keys to a clicked Battery table"
    (let ((session (%focus-session
                    :process :basic-p t :columns 80 :rows 24
                    :config (ntop.shared.application:make-application-config
                             :theme :default :basic-p t :battery-p t))))
      (%table-session-press session "H" "H" "K")
      (cl-weave:expect (%focus-session-place session) :to-be :memory)
      (%panel-session-click-widget session :temperature)
      (cl-weave:expect (%table-session-focus-id session)
                       :to-equal '(:battery :battery))))
  (cl-weave:it-each
      ((:network) (:cpu) (:process))
      "leaves a focused Battery table for a clicked ~A"
      (target)
    (let ((session (%focus-session
                    :process :basic-p t :columns 80 :rows 24
                    :config (ntop.shared.application:make-application-config
                             :theme :default :basic-p t :battery-p t))))
      (%table-session-press session "H" "H")
      (cl-weave:expect (%focus-session-place session) :to-be :battery)
      (if (eq target :process)
          (dotimes (count 2)
            (%session-click-area session :basic-table-arrow 1))
          (%panel-session-click-widget session target))
      (cl-weave:expect (%focus-session-place session) :to-be target))))
