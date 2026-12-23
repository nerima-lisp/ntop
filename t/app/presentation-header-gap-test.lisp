(in-package #:ntop.test)

(defun %header-gap-row (screen needle)
  (loop for y below (cl-tty-kit:screen-height screen)
        when (search needle (cl-tty-kit:screen-row-string screen y))
          return y))

(defun %header-gap-first-item-row (areas action)
  (let ((area (find action areas :key #'ntop.ui:clickable-area-action)))
    (and area
         (ntop.ui:rectangle-y (ntop.ui:clickable-area-rectangle area)))))

(defun %header-gap-basic-render (selection)
  (let ((state (ntop.app.domain:make-app-state))
        (config (%wp12b-screen-config)))
    (setf (ntop.shared.application:application-config-basic-p config) t
          (gethash :basic-table-selection
                   (ntop.app.domain:app-state-widget-v-states state))
          selection)
    (%wp12b-screen-render 80 24 :state state :config config)))

(defun %header-gap-cpu-legend (height)
  (let* ((screen (cl-tty-kit:make-screen 20 height))
         (areas
           (let ((ntop.cpu.presentation::*cpu-legend-external-frame-p* t))
             (ntop.cpu.presentation::%draw-cpu-legend
              screen
              (ntop.ui:make-rectangle :x 0 :y 0 :width 20 :height height)
              (ntop.ui:make-table-state)
              (getf (%f1-cpu-fixture-series) :sample)
              (ntop.shared.application:make-application-config)
              "default"))))
    (values screen areas)))

(cl-weave:describe "CPU list without header gap"
  (cl-weave:it-each
      ((4) (6) (7) (16))
      "puts All directly under the header at height ~D"
      (height)
    (multiple-value-bind (screen areas) (%header-gap-cpu-legend height)
      (cl-weave:expect (%header-gap-row screen "CPU") :to-equal 1)
      (cl-weave:expect (%header-gap-row screen "All") :to-equal 2)
      (cl-weave:expect (%header-gap-first-item-row areas :select-row)
                       :to-equal 2)))
  (cl-weave:it-each
      ((:process "PID") (:disks "Disk") (:temperature "Sensor"))
      "shows the basic ~A header with its first row directly below"
      (selection header)
    (multiple-value-bind (areas screen) (%header-gap-basic-render selection)
      (let ((header-y (%header-gap-row screen header)))
        (cl-weave:expect (integerp header-y) :to-be t)
        (cl-weave:expect (%header-gap-first-item-row areas :select-row)
                         :to-equal (1+ header-y)))))
  (cl-weave:it "starts the sort menu choices directly under its title"
    (let* ((screen (cl-tty-kit:make-screen 12 8))
           (areas
             (ntop.ui:draw-widget
              :process-sort-menu
              screen
              (ntop.ui:make-rectangle :x 0 :y 0 :width 12 :height 8)
              (ntop.ui:make-table-state)
              (ntop.process.presentation:make-process-table-config)
              nil)))
      (cl-weave:expect (%header-gap-first-item-row areas :sort-choice)
                       :to-equal 1)))
  (cl-weave:it "puts the battery rate directly under the charge bar"
    (let* ((screen (cl-tty-kit:make-screen 32 8))
           (sample (%battery-test-sample)))
      (ntop.ui:draw-widget
       :battery
       screen
       (ntop.ui:make-rectangle :x 0 :y 0 :width 32 :height 8)
       (ntop.ui:make-table-state)
       nil
       sample)
      (cl-weave:expect (%header-gap-row screen "Rate")
                       :to-equal (1+ (%header-gap-row screen "[")))))
  (cl-weave:it "selects the item of the clicked row"
    (let* ((screen (cl-tty-kit:make-screen 12 8))
           (state (ntop.ui:make-table-state))
           (areas
             (ntop.ui:draw-table
              screen
              (ntop.ui:make-rectangle :x 0 :y 0 :width 12 :height 8)
              state
              (ntop.ui:make-table-config
               :columns (list (ntop.ui:make-table-column
                               :id :name :header "Name" :width 8
                               :value-function #'identity)))
              (list "first" "second" "third")))
           (area (find 1 areas :key #'ntop.ui:clickable-area-value)))
      (cl-weave:expect
       (search "second"
               (cl-tty-kit:screen-row-string
                screen
                (ntop.ui:rectangle-y (ntop.ui:clickable-area-rectangle area))))
       :to-equal 0))))
