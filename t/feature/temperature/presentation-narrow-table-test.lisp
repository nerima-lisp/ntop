(in-package #:ntop.test)

(cl-weave:describe "Narrow temperature table"
  (cl-weave:it-each ((22) (24) (26))
      "shortens long sensor names and keeps the readings in ~D columns"
      (width)
    (let ((target (%temperature-screen-target width 4)))
      (ntop.ui:draw-widget
       :temperature target
       (ntop.ui:make-rectangle :x 0 :y 0 :width width :height 4)
       (ntop.ui:make-table-state)
       (ntop.temperature.presentation:make-temperature-table-config)
       (ntop.temperature.domain:make-temperature-sample
        :sampled-at 0
        :sensors (loop for celsius in '(44 45)
                       collect (ntop.temperature.domain:make-temperature-sensor
                                :name "NAND CH0 temperature"
                                :temperature-celsius celsius))))
      (let ((text (%temperature-screen-golden target)))
        (cl-weave:expect
         (loop for expected in '("Temp" "NAND" "…" "44°C" "45°C")
               unless (search expected text)
                 collect expected)
         :to-equal nil)))))
