(in-package #:ntop.test)

(defun %network-layout-lines (screen x y width height)
  (loop for row from y below (+ y height)
        collect (subseq (cl-tty-kit:screen-row-string screen row)
                        x (+ x width))))

(defun %basic-packet-lines (width)
  (let ((screen (cl-tty-kit:make-screen width 4)))
    (ntop.ui:draw-widget
     :network screen
     (ntop.ui:make-rectangle :x 0 :y 0 :width width :height 4)
     nil
     (ntop.shared.application:make-application-config
      :basic-p t :network-show-packets-p t)
     (vector (%f4-sample 1d0 1000 2000 10 20)
             (%f4-sample 3d0 81000 6000 30 40)))
    (mapcar (lambda (line) (string-right-trim " " line))
            (%network-layout-lines screen 0 0 width 4))))

(cl-weave:describe "network layout"
  (cl-weave:it-each
   ((41 ("RX: 320.0K/s         RX Pkt: 10pkt/s"
         "TX: 16.0K/s          TX Pkt: 10pkt/s"
         "Total RX: 81.0KB     Avg RX Pkt: 4.0KB"
         "Total TX: 6.0KB      Avg TX Pkt: 200.0B"))
    (59 ("RX: 320.0K/s                  RX Pkt: 10pkt/s"
         "TX: 16.0K/s                   TX Pkt: 10pkt/s"
         "Total RX: 81.0KB              Avg RX Pkt: 4.0KB"
         "Total TX: 6.0KB               Avg TX Pkt: 200.0B"))
    (60 (" RX: 320.0K/s   Total RX: 81.  RX Pkt: 10pkt  Avg RX Pkt: 4"
         " TX: 16.0K/s    Total TX: 6.0  TX Pkt: 10pkt  Avg TX Pkt: 2"
         "" "")))
   "lays out ~A columns of basic packet details as btm does"
   (width expected)
   (cl-weave:expect (%basic-packet-lines width) :to-equal expected))
  (cl-weave:it "closes both frames of the old legend and spaces its columns"
    (let ((config (%wp12b-screen-default-config)))
      (setf (ntop.shared.application:application-config-network-use-old-legend-p
             config)
            t)
      (multiple-value-bind (areas screen)
          (%wp12b-screen-render 80 24 :config config)
        (declare (ignore areas))
        (cl-weave:expect
         (%network-layout-lines screen 0 6 32 6)
         :to-equal
         '("┌ Network ─────────────────────┐"
           "└──────────────────────────────┘"
           "┌──────────────────────────────┐"
           "│RX      TX      Total  Total T│"
           "│4.8Kb/s 9.6Kb/s 2.4KB  5.2KB  │"
           "└──────────────────────────────┘")))))
  (cl-weave:it-each
   ((:network-use-old-legend-p 80 8 1 (0 10 20 30 40 49 59 69)
     (:rx :tx :total-rx :total-tx :rx :tx :rx :tx))
    (:basic-p 50 4 0 (25) (:rx))
    (:basic-p 50 4 2 (0 25) (:total-rx :total-rx)))
   "colors the packet details of ~A as btm does"
   (option width height row columns roles)
   (let* ((screen (cl-tty-kit:make-screen width height))
          (config (ntop.shared.application:make-application-config
                   option t :network-show-packets-p t)))
     (ntop.ui:draw-widget
      :network screen
      (ntop.ui:make-rectangle :x 0 :y 0 :width width :height height)
      nil config
      (vector (%f4-sample 1d0 1000 2000 10 20)
              (%f4-sample 3d0 81000 6000 30 40)))
     (cl-weave:expect
      (loop for column in columns
            collect (cl-tty-kit:cell-style
                     (cl-tty-kit:screen-cell
                      screen
                      (if (eq option :basic-p) column (1+ column))
                      (if (eq option :basic-p) row (- height 2)))))
      :to-equal
      (loop for role in roles
            collect (ntop.ui:presentation-theme-style :default role)))))
  (cl-weave:it-each
   ((0 2 nil nil) (0 3 nil t) (0 3 t nil) (1 2 nil t) (3 2 nil t) (0 4 t nil) (0 5 t t))
   "draws a graph from row ~A in ~A rows, time labels ~A, only below the second screen row"
   (y height time-labels-p drawn-p)
   (let ((screen (cl-tty-kit:make-screen 60 12)))
     (ntop.ui:draw-widget
      :network screen
      (ntop.ui:make-rectangle :x 0 :y y :width 60 :height height)
      nil
      (ntop.shared.application:make-application-config
       :auto-hide-time-p t :time-label-timer-running-p time-labels-p)
      (vector (%f4-sample 1d0 1000 2000 10 20)
              (%f4-sample 3d0 81000 6000 30 40)))
     (cl-weave:expect
      (notevery (lambda (line) (string= "" (string-trim " " line)))
                (%network-layout-lines screen 0 (1+ y) 60 (1- height)))
      :to-be drawn-p)))
  (cl-weave:it "keeps the title of a one-row graph frame above the old legend"
    (let ((screen (cl-tty-kit:make-screen 30 5)))
      (ntop.ui:draw-widget
       :network screen
       (ntop.ui:make-rectangle :x 0 :y 0 :width 30 :height 5)
       nil
       (ntop.shared.application:make-application-config
        :network-use-old-legend-p t)
       (vector (%f4-sample 1d0 1000 2000 10 20)
               (%f4-sample 3d0 81000 6000 30 40)))
      (cl-weave:expect (search " Network " (cl-tty-kit:screen-row-string screen 0))
                       :to-equal 1)))
  (cl-weave:it-each
   ((30 4 ((0 7) (8 15) (16 22) (23 30)))
    (28 8 ((0 3) (4 6) (7 10) (11 14) (15 17) (18 21) (22 24) (25 28)))
    (31 4 ((0 7) (8 15) (16 23) (24 31)))
    (2 4 ((0 0) (1 1) (2 2) (3 3))))
   "divides ~A cells into ~A old legend columns as btm does"
   (width count expected)
   (cl-weave:expect
    (ntop.network.presentation::%network-old-legend-columns width count)
    :to-equal expected)))
