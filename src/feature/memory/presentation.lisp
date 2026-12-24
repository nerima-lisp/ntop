(in-package #:ntop.memory.presentation)

(defun %memory-counter-p (value)
  (and (integerp value) (not (minusp value))))

(defun %memory-series-entry (series samples-key used-key total-key name style)
  (let ((samples (getf series samples-key))
        (used (getf series used-key))
        (total (getf series total-key)))
    (when (and (vectorp samples)
               (plusp (array-total-size samples))
               (%memory-counter-p used)
               (%memory-counter-p total)
               (plusp total))
      (list (ntop.ui:make-chart-series
             :name (ntop.ui:format-memory-legend name used total)
             :style style
             :samples samples)
            total))))

(defun %memory-chart-series (series theme include-cache-p)
  (let* ((entries
           (remove nil
                   (list (%memory-series-entry
                          series :ram-samples :ram-used-bytes :ram-total-bytes
                          "RAM" (ntop.ui:presentation-theme-style theme :ram))
                         (%memory-series-entry
                          series :swap-samples :swap-used-bytes :swap-total-bytes
                          "SWP" (ntop.ui:presentation-theme-style theme :swap))
                         (when include-cache-p
                           (%memory-series-entry
                            series :cache-samples :cache-used-bytes
                            :cache-total-bytes "CACHE"
                            (ntop.ui:presentation-theme-style theme :cache))))))
         (gpu-series
           (remove-if-not
            (lambda (item)
              (plusp
               (array-total-size (ntop.ui:chart-series-samples item))))
            (getf series :gpu-memory-series)))
         (gpu-total (getf series :gpu-memory-total-bytes))
         (maximum-total
           (if entries (loop for entry in entries maximize (second entry)) 1d0)))
    (when (and gpu-series
               (not (and (integerp gpu-total) (plusp gpu-total))))
      (error "A positive integer GPU memory total is required for sampled GPU series."))
    (values
     (append (mapcar (function first) entries) gpu-series)
     (float (if gpu-series (max maximum-total gpu-total) maximum-total) 1d0)
     (mapcar (function first) entries))))

(defun %memory-gpu-legend-series (readings)
  (loop for reading in readings
        for text = (ntop.ui:format-gpu-legend reading)
        when text
          collect (ntop.ui:make-chart-series
                   :name text
                   :style (ntop.ui:gpu-reading-style reading))))

(defun %memory-title (readings width)
  (let* ((plain " Memory ")
         (gpu-text
           (ntop.ui:format-gpu-title
            readings
            (- width (length plain) (length "─  ")))))
    (if gpu-text
        (format nil "~A─ ~A " plain gpu-text)
        plain)))

(defun %memory-chart-config (theme config maximum &optional show-time-labels-p series)
  (let* ((latest-time
           (loop for item in series
                 for samples = (ntop.ui:chart-series-samples item)
                 when (plusp (length samples))
                   maximize
                   (ntop.shared.domain:history-sample-sampled-at
                    (aref samples (1- (length samples))))))
         (legend-position
           (ntop.shared.application:application-config-memory-legend-position
            config))
         (window
           (ntop.shared.application:application-config-time-window-seconds
            config)))
    (ntop.ui:make-chart-config
     :x-start (and latest-time (- latest-time window))
     :x-end latest-time
     :y-min 0d0
     :y-max (max 1d0 maximum)
     :y-labels (list "  0%" "100%")
     :x-labels (when show-time-labels-p
                 (ntop.ui:format-time-axis-labels (round (* window 1000))))
     :theme-name theme
     :legend-position (unless (eq legend-position :none) legend-position)
     :legend-width-ratio 3/4
     :legend-height-ratio 3/4
     :dot-marker-p
     (ntop.shared.application:application-config-dot-marker-p config))))

(defun %draw-memory-title (target rectangle theme title)
  (let* ((width (ntop.ui:rectangle-width rectangle))
         (visible (subseq title 0 (min width (length title)))))
    (when (and (plusp width)
               (plusp (ntop.ui:rectangle-height rectangle)))
      (cl-tty-kit:screen-write-string
       target
       (ntop.ui:rectangle-x rectangle)
       (ntop.ui:rectangle-y rectangle)
       visible
       :style (ntop.ui:presentation-theme-style theme :widget-title)))))

(defun %draw-memory-chart (target rectangle config series theme)
  (multiple-value-bind (chart-series maximum legend-series)
      (%memory-chart-series
       series
       theme
       (ntop.shared.application:application-config-enable-cache-memory-p
        config))
    (let* ((height (ntop.ui:rectangle-height rectangle))
           (chart-rectangle
             (when (> height 2)
               (ntop.ui:make-rectangle
                :x (ntop.ui:rectangle-x rectangle)
                :y (1+ (ntop.ui:rectangle-y rectangle))
                :width (ntop.ui:rectangle-width rectangle)
                :height (1- height))))
           (chart-config
             (%memory-chart-config
              theme
              config
              maximum
              (ntop.shared.application:application-config-time-labels-visible-p
               config (1+ height))
              chart-series))
           (readings (getf series :gpu-readings))
           (gpu-legend-series (%memory-gpu-legend-series readings))
           (gpu-in-legend-p
             (and chart-rectangle
                  gpu-legend-series
                  (ntop.ui:chart-legend-accepts-p
                   (ntop.ui:chart-plot-rectangle chart-rectangle chart-config)
                   legend-series
                   gpu-legend-series
                   chart-config))))
      (when (plusp height)
        (%draw-memory-title
         target rectangle theme
         (%memory-title (unless gpu-in-legend-p readings)
                        (ntop.ui:rectangle-width rectangle)))
        (when chart-rectangle
          (ntop.ui:draw-time-chart
           target chart-rectangle chart-config chart-series
           :legend-series (if gpu-in-legend-p
                              (append legend-series gpu-legend-series)
                              legend-series)))))))

(defun %memory-gauge-label (used total percent-p)
  (cond
    ((not percent-p) (ntop.ui:format-memory-fraction used total))
    ((zerop total) (ntop.ui:format-memory-percentage 0 1))
    (t (ntop.ui:format-memory-percentage used total))))

(defun %draw-memory-gauge (target rectangle series theme)
  (let ((row-index 0))
    (dolist (entry '((:ram-used-bytes :ram-total-bytes "RAM" :ram)
                     (:swap-used-bytes :swap-total-bytes "SWP" :swap)
                     (:cache-used-bytes :cache-total-bytes "CHE" :cache)
                     (:arc-used-bytes :arc-total-bytes "ARC" :arc)))
      (destructuring-bind (used-key total-key label role) entry
        (let* ((raw-used (getf series used-key))
               (raw-total (getf series total-key))
               (initial-ram-p (and (eq role :ram)
                                   (null raw-used)
                                   (null raw-total)))
               (used (if initial-ram-p 0 raw-used))
               (total (if initial-ram-p 0 raw-total)))
          (when (and (< row-index (ntop.ui:rectangle-height rectangle))
                     (%memory-counter-p used)
                     (%memory-counter-p total)
                     (or (eq role :ram) (plusp total)))
            (ntop.ui:draw-basic-memory-gauge
             target
             (ntop.ui:make-rectangle
              :x (1+ (ntop.ui:rectangle-x rectangle))
              :y (+ (ntop.ui:rectangle-y rectangle) row-index)
              :width (max 0 (- (ntop.ui:rectangle-width rectangle) 2))
              :height 1)
             used
             total
             (%memory-gauge-label used total (getf series :percent-p))
             (ntop.ui:presentation-theme-style theme role)
             label)
            (incf row-index)))))
    target))

(ntop.ui:define-widget :memory (target rectangle state config series)
  (declare (ignore state))
  (let ((theme (string-downcase
                (string
                 (ntop.shared.application:application-config-theme config)))))
    (if (ntop.shared.application:application-config-basic-p config)
        (%draw-memory-gauge target rectangle series theme)
        (%draw-memory-chart target rectangle config series theme)))
  nil)
