(in-package #:ntop.test)

(defun %scroll-bar-column (height item-count selected-index)
  (coerce (or (ntop.ui:scroll-bar-cells height item-count 2 selected-index)
              (make-list height :initial-element #\Space))
          'string))

(defun %scroll-bar-violations (predicate)
  (loop for height from 1 to 30
        sum (loop for item-count from 0 to 200
                  sum (loop for viewport from 1 to 30
                            sum (funcall predicate height item-count viewport)))))

(defun %scroll-bar-right-column (screen x first-row last-row)
  (coerce (loop for row from first-row to last-row
                collect (cl-tty-kit:cell-char (cl-tty-kit:screen-cell screen x row)))
          'string))

(defun %scroll-bar-draw (widget width height config data &optional (selected 0))
  (let ((screen (cl-tty-kit:make-screen width height)))
    (ntop.ui:draw-widget widget
                         screen
                         (ntop.ui:make-rectangle :x 0 :y 0 :width width :height height)
                         (ntop.ui:make-table-state :selected-index selected)
                         config
                         data)
    screen))

(defun %scroll-bar-disk-rows (count)
  (loop for index below count
        collect (list :disk (format nil "disk~D" index) :mount "/" :used 1 :free 1
                      :total 2)))

(defun %scroll-bar-process-rows (count)
  (loop for index from 1 to count
        collect (%f8b-process-table-row index "worker" 1 1 1024 1)))

(cl-weave:describe "Table scroll bar"
  (cl-weave:it "shows only the thumb at height one"
    (cl-weave:expect (%scroll-bar-column 1 3 0) :to-equal "█"))
  (cl-weave:it "omits the arrows at height two with the thumb at the top"
    (cl-weave:expect (%scroll-bar-column 2 3 0) :to-equal "█ "))
  (cl-weave:it "omits the arrows at height two with the thumb at the bottom"
    (cl-weave:expect (%scroll-bar-column 2 3 2) :to-equal " █"))
  (cl-weave:it "fills the one-cell track at height three"
    (cl-weave:expect (%scroll-bar-column 3 3 0) :to-equal "▲█▼"))
  (cl-weave:it "starts the thumb below the upper arrow"
    (cl-weave:expect (%scroll-bar-column 4 3 0) :to-equal "▲█ ▼"))
  (cl-weave:it "ends the thumb above the lower arrow"
    (cl-weave:expect (%scroll-bar-column 4 3 2) :to-equal "▲ █▼"))
  (cl-weave:it "draws nothing when every row fits"
    (cl-weave:expect (%scroll-bar-column 3 2 0) :to-equal "   "))
  (cl-weave:it "draws nothing without rows or height"
    (cl-weave:expect (%scroll-bar-column 3 0 0) :to-equal "   ")
    (cl-weave:expect (ntop.ui:scroll-bar-cells 0 3 2 0) :to-equal nil))
  (cl-weave:it "keeps a non-empty thumb inside the track for every size and selection"
    (cl-weave:expect
     (%scroll-bar-violations
      (lambda (height item-count viewport)
        (loop for selected below item-count
              count (multiple-value-bind (start length track)
                        (ntop.ui:scroll-bar-thumb height item-count viewport selected)
                      (and start
                           (not (and (>= start 0) (>= length 1)
                                     (<= (+ start length) track))))))))
     :to-equal 0))
  (cl-weave:it "never moves the thumb up as the selection grows"
    (cl-weave:expect
     (%scroll-bar-violations
      (lambda (height item-count viewport)
        (loop with previous = 0
              for selected below item-count
              for start = (ntop.ui:scroll-bar-thumb height item-count viewport selected)
              count (and start (< start previous))
              do (setf previous (or start 0)))))
     :to-equal 0))
  (cl-weave:it "draws a bar exactly when the rows overflow"
    (cl-weave:expect
     (%scroll-bar-violations
      (lambda (height item-count viewport)
        (if (eq (> item-count viewport)
                (not (null (ntop.ui:scroll-bar-thumb height item-count viewport 0))))
            0
            1)))
     :to-equal 0))
  (cl-weave:it "reserves the last column of the Disks table and leaves the header alone"
    (let ((screen (%scroll-bar-draw :disk 96 5
                                    (ntop.disk.presentation:make-disk-table-config)
                                    (%scroll-bar-disk-rows 6))))
      (cl-weave:expect (%scroll-bar-right-column screen 95 1 4) :to-equal " ▲█▼")))
  (cl-weave:it "draws the bar on the Temperatures and Processes tables"
    (let ((temperature
            (%scroll-bar-draw
             :temperature 40 5
             (ntop.temperature.presentation:make-temperature-table-config)
             (ntop.temperature.domain:make-temperature-sample
              :sampled-at 0
              :sensors (loop for index below 6
                             collect (ntop.temperature.domain:make-temperature-sensor
                                      :name (format nil "s~D" index)
                                      :temperature-celsius 40)))))
          (process
            (%scroll-bar-draw :process-table 80 5
                              (ntop.process.presentation:make-process-table-config)
                              (%scroll-bar-process-rows 6))))
      (cl-weave:expect (%scroll-bar-right-column temperature 39 2 4) :to-equal "▲█▼")
      (cl-weave:expect (%scroll-bar-right-column process 79 2 4) :to-equal "▲█▼")))
  (cl-weave:it "draws the CPU list bar in the text color, not the row color"
    (let* ((sample (getf (%f1-cpu-fixture-series) :sample))
           (config (ntop.shared.application:make-application-config))
           (screen (cl-tty-kit:make-screen 20 4))
           (reference (cl-tty-kit:make-screen 1 1)))
      (ntop.cpu.presentation::%draw-cpu-legend
       screen
       (ntop.ui:make-rectangle :x 0 :y 0 :width 20 :height 4)
       (ntop.ui:make-table-state)
       sample config "default")
      (cl-tty-kit:screen-write-string
       reference 0 0 "█" :style (ntop.ui:presentation-theme-style "default" :text))
      (cl-weave:expect (%scroll-bar-right-column screen 19 1 3) :to-equal "▲█▼")
      (loop for row from 1 to 3
            do (cl-weave:expect
                (cl-tty-kit:cell-style (cl-tty-kit:screen-cell screen 19 row))
                :to-equal
                (cl-tty-kit:cell-style (cl-tty-kit:screen-cell reference 0 0))))))
  (cl-weave:it "ends the selected-row highlight before the bar"
    (let* ((screen (%scroll-bar-draw :disk 96 5
                                     (ntop.disk.presentation:make-disk-table-config)
                                     (%scroll-bar-disk-rows 6)))
           (row-style (cl-tty-kit:cell-style (cl-tty-kit:screen-cell screen 0 2))))
      (cl-weave:expect
       (cl-tty-kit:cell-style (cl-tty-kit:screen-cell screen 94 2))
       :to-equal row-style)
      (cl-weave:expect
       (equal (cl-tty-kit:cell-style (cl-tty-kit:screen-cell screen 95 2)) row-style)
       :to-equal nil)))
  (cl-weave:it "gives the sort menu and tables without opting in no bar"
    (let ((menu (%scroll-bar-draw :process-sort-menu 10 4
                                  (ntop.process.presentation:make-process-table-config)
                                  nil))
          (plain (ntop.ui:make-table-config
                  :columns (list (ntop.ui:make-table-column :id :value :header "V")))))
      (cl-weave:expect (find #\█ (cl-tty-kit:screen-to-string menu)) :to-equal nil)
      (cl-weave:expect (ntop.ui:table-config-scroll-bar-p plain) :to-equal nil)))
  (cl-weave:it "draws nothing in an area without width"
    (let ((screen (cl-tty-kit:make-screen 2 3)))
      (ntop.ui:draw-scroll-bar
       screen (ntop.ui:make-rectangle :x 1 :y 0 :width 0 :height 3) 9 1 0)
      (cl-weave:expect (find #\█ (cl-tty-kit:screen-to-string screen)) :to-equal nil))))
