(in-package #:ntop.test)

;; First rows drawn by btm 0.15.0 -b with every CPU at 100%.
(cl-weave:describe "narrow basic CPU gauges"
  (cl-weave:it-each
      ((5 "  100") (6 " 10010") (7 " 101001") (8 " 1010101")
       (10 " 100101001") (11 " 1001001010") (13 " 100100%10010")
       (14 " 100%100100%10") (16 " 100%100%100%100")
       (19 " 100% 100% 100%100%") (20 " 100% 100% 100% 100%"))
      "writes whole percentages at ~A columns as btm does"
      (width expected)
    (let ((screen (cl-tty-kit:make-screen width 1)))
      (ntop.ui:draw-basic-cpu-gauges
       screen (%chart-test-rectangle 0 0 width 1)
       (loop repeat 4
             collect (ntop.ui:make-gauge-value
                      :start-label "CPU" :inner-label "100%" :ratio 1d0)))
      (cl-weave:expect
       (cl-tty-kit:screen-row-string screen 0) :to-equal expected))))
