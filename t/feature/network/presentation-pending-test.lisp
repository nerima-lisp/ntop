(in-package #:ntop.test)

(cl-weave:describe "network presentation before the first sample"
  (cl-weave:it "draws the time axis before the first sample"
    (let ((screen (cl-tty-kit:make-screen 50 9)))
      (ntop.ui:draw-widget
       :network screen
       (ntop.ui:make-rectangle :x 0 :y 0 :width 50 :height 9)
       nil
       (ntop.shared.application:make-application-config
        :time-window-seconds 60)
       #())
      (let ((axis (cl-tty-kit:screen-row-string screen 7))
            (labels (cl-tty-kit:screen-row-string screen 8)))
        (cl-weave:expect (and (search "└──" axis) t) :to-be t)
        (cl-weave:expect (and (search "60s" labels) t) :to-be t)
        (cl-weave:expect
         (search "0s" labels :from-end t) :to-be 48)))))
