(in-package #:ntop.network.presentation)

(defun %network-chart-config (rectangle latest maximum config)
  (multiple-value-bind (y-maximum y-labels) (%network-axis-data maximum config)
    (let* ((logarithmic-p
            (ntop.shared.application:application-config-network-use-log-p config))
           (binary-prefix-p
            (ntop.shared.application:application-config-binary-prefix-p config))
           (legend-position
            (ntop.shared.application:application-config-network-legend-position config))
           (scale
            (ntop.network.domain:network-axis-scaling logarithmic-p binary-prefix-p))
           (window
            (ntop.shared.application:application-config-time-window-seconds config))
           (latest-time (and latest (ntop.shared.domain:sample-record-sampled-at latest)))
           (old-legend-p
            (%network-old-legend-p config))
           (labels-visible-p
            (ntop.shared.application:application-config-time-labels-visible-p
             config
             (1+ (ntop.ui:rectangle-height rectangle)))))
      (ntop.ui:make-chart-config :x-start
                                 (and latest-time (- latest-time window))
                                 :x-end latest-time
                                 :y-min 0d0
                                 :y-max y-maximum
                                 :y-scale scale
                                 :y-labels y-labels
                                 :x-labels
                                 (and labels-visible-p
                                      latest-time
                                      (list (format nil "~As" (round window)) "0s"))
                                 :theme-name
                                 (string-downcase
                                  (string
                                   (ntop.shared.application:application-config-theme
                                    config)))
                                 :legend-position
                                 (unless (or old-legend-p (eq legend-position :none))
                                   legend-position)
                                 :legend-width-ratio (if old-legend-p 0 9/10)
                                 :legend-height-ratio (if old-legend-p 0 3/4)
                                 :dot-marker-p
                                 (ntop.shared.application:application-config-dot-marker-p
                                  config)))))

(defun %network-axis-data (maximum config)
  (let ((unit (ntop.shared.application:application-config-data-unit config))
        (prefix-system (%network-prefix-system config)))
    (if (ntop.shared.application:application-config-network-use-log-p config)
        (%network-log-axis-data maximum prefix-system unit)
        (ntop.ui:format-network-axis-labels maximum prefix-system unit))))

(defun %network-log-axis-data (maximum prefix-system unit)
  (let* ((base
          (if (eq prefix-system :binary)
              2d0
              10d0))
         (levels (cdr (assoc prefix-system +network-log-axis-levels+)))
         (prefixes (cdr (assoc prefix-system +network-log-axis-prefixes+)))
         (level-count
          (or
           (position-if
            (lambda (level)
              (< maximum (expt base level)))
            levels)
           (1- (length levels))))
         (upper (nth level-count levels))
         (unit-text
          (if (eq unit :bit)
              "b"
              "B"))
         (zero-padding
          (if (eq prefix-system :binary)
              "  "
              " "))
         (labels (cons
                  (format nil
                    "~A0~A"
                    zero-padding
                    unit-text)
                  (loop for
                    prefix
                    in
                    (subseq prefixes 0 (min (+ level-count 2) (length prefixes)))
                    collect
                    (format nil "1~A~A" prefix unit-text)))))
    (values upper labels)))

(defun %draw-network-old-legend (target rectangle latest previous baseline config)
  (let* ((show-packets-p
          (ntop.shared.application:application-config-network-show-packets-p config))
         (headers
          (if show-packets-p
              '("RX" "TX" "Total RX" "Total TX" "RX Pkts" "TX Pkts" "Avg RX" "Avg TX")
              '("RX" "TX" "Total RX" "Total TX")))
         (theme (ntop.shared.application:application-config-theme config)))
    (%network-draw-columns target
                           rectangle
                           headers
                           (make-list (length headers)
                                      :initial-element
                                      (ntop.ui:presentation-theme-style theme
                                                                        :table-header))
                           0)
    (%network-draw-columns target
                           rectangle
                           (%network-legend-values latest previous baseline config
                                                   show-packets-p)
                           (%network-value-styles theme show-packets-p)
                           1)))

(defun %network-legend-values (latest previous baseline config show-packets-p)
  (let* ((unit (ntop.shared.application:application-config-data-unit config))
         (rx-rate
          (and previous
               latest
               (ntop.network.domain:network-rate previous latest :rx :unit unit)))
         (tx-rate
          (and previous
               latest
               (ntop.network.domain:network-rate previous latest :tx :unit unit)))
         (prefix (%network-prefix-system config))
         (rx-total (%network-total-bytes latest :rx baseline config))
         (tx-total (%network-total-bytes latest :tx baseline config)))
    (append
     (list (%network-rate-text rx-rate prefix config)
           (%network-rate-text tx-rate prefix config)
           (%network-total-text rx-total prefix)
           (%network-total-text tx-total prefix))
     (when show-packets-p
       (list (%network-packet-rate-text previous latest :rx)
             (%network-packet-rate-text previous latest :tx)
             (%network-average-packet-size-text
              (and previous
                   latest
                   (ntop.network.domain:network-average-packet-size previous latest :rx))
              config)
             (%network-average-packet-size-text
              (and previous
                   latest
                   (ntop.network.domain:network-average-packet-size previous latest :tx))
              config))))))

(defun %network-value-styles (theme show-packets-p)
  (append
   (list (ntop.ui:presentation-theme-style theme :rx)
         (ntop.ui:presentation-theme-style theme :tx)
         (ntop.ui:presentation-theme-style theme :total-rx)
         (ntop.ui:presentation-theme-style theme :total-tx))
   (when show-packets-p
     (list (ntop.ui:presentation-theme-style theme :rx)
           (ntop.ui:presentation-theme-style theme :tx)
           (ntop.ui:presentation-theme-style theme :total-rx)
           (ntop.ui:presentation-theme-style theme :total-tx)))))

(defun %network-old-legend-columns (width count)
  "Return the start and end of COUNT columns that share WIDTH with one-cell gaps."
  (let ((share (max 0 (/ (- width (1- count)) count))))
    (flet ((nearest (position) (floor (+ position 1/2))))
      (loop for index below count
            for start = (* index (1+ share))
            collect (list (nearest start) (nearest (+ start share)))))))

(defun %network-draw-columns (target rectangle values styles row-offset)
  (loop for value in values
        for style in styles
        for (start end) in (%network-old-legend-columns
                            (ntop.ui:rectangle-width rectangle)
                            (length values))
        do (%network-write-text target
                                rectangle
                                (+ (ntop.ui:rectangle-x rectangle) start)
                                (+ (ntop.ui:rectangle-y rectangle) row-offset)
                                value
                                (- end start)
                                style)))

(defun %network-rate-text (quantity prefix-system config)
  (if quantity
      (let* ((unit
               (ntop.shared.application:application-config-data-unit config))
             (text
               (ntop.ui:format-network-rate
                (ntop.shared.domain:quantity-value quantity)
                prefix-system
                unit)))
        (if (and (ntop.shared.application:application-config-basic-p config)
                 (eq unit :byte)
                 (>= (length text) 3)
                 (string= "B/s" (subseq text (- (length text) 3))))
            (concatenate 'string
                         (subseq text 0 (- (length text) 3))
                         "/s")
            text))
      "N/A"))

(defun %network-total-text (bytes prefix-system)
  (if bytes
      (ntop.ui:format-network-total (* bytes 8) prefix-system)
      "N/A"))

(defun %network-packet-rate-text (previous latest direction)
  (let ((rate
         (and previous
              latest
              (ntop.network.domain:network-packet-rate-per-second previous
                                                                  latest
                                                                  direction))))
    (if rate
        (format nil "~Dpkt/s" (round rate))
        "N/A")))

(defparameter +network-basic-labels+
  '("RX" "TX" "Total RX" "Total TX" "RX Pkt" "TX Pkt" "Avg RX Pkt" "Avg TX Pkt"))

(defun %draw-network-basic (target rectangle latest previous baseline config)
  (let* ((theme (ntop.shared.application:application-config-theme config))
         (show-packets-p
           (ntop.shared.application:application-config-network-show-packets-p config))
         (values
           (%network-legend-values latest previous baseline config show-packets-p))
         (width (ntop.ui:rectangle-width rectangle))
         (grid-p (and show-packets-p (< width 60)))
         (row-count (if grid-p 4 2))
         (margin (if grid-p 0 1))
         (column-count (/ (length values) row-count)))
    (flet ((column-start (column)
             (floor (+ (/ (* width column) column-count) 1/2))))
      (loop for value in values
            for label in +network-basic-labels+
            for style in (%network-value-styles theme show-packets-p)
            for index from 0
            do (multiple-value-bind (column row) (floor index row-count)
                 (let ((start (column-start column)))
                   (%network-write-text
                    target
                    rectangle
                    (+ (ntop.ui:rectangle-x rectangle) start margin)
                    (+ (ntop.ui:rectangle-y rectangle) row)
                    (format nil "~A: ~A" label value)
                    (max 0 (- (column-start (1+ column)) start (* 2 margin)))
                    style)))))))

(defun %network-write-text (target rectangle x y text width style)
  (let* ((left (ntop.ui:rectangle-x rectangle))
         (top (ntop.ui:rectangle-y rectangle))
         (right
          (min (+ left (ntop.ui:rectangle-width rectangle))
               (cl-tty-kit:screen-width target)))
         (bottom
          (min (+ top (ntop.ui:rectangle-height rectangle))
               (cl-tty-kit:screen-height target)))
         (visible-width (max 0 (min width (- right x))))
         (visible (ntop.ui::chart-clip-text text visible-width)))
    (when (and (plusp (length visible)) (< y bottom))
      (cl-tty-kit:screen-write-string target x y visible :style style))))
