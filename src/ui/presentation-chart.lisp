(in-package #:ntop.ui)

(defparameter +braille-dot-bits+
  #2A((1 8) (2 16) (4 32) (64 128)))

(defun chart-plot-rectangle (rectangle config)
  "Return the plot area, the label width, and whether the Y axis and X labels are drawn."
  (let* ((y-label-width
          (loop for label in (chart-config-y-labels config)
                maximize (chart-text-width label) into width
                finally (return (or width 0))))
         (x-labels-p (and (chart-config-x-labels config)
                          (>= (rectangle-height rectangle) 2)))
         (x-label-width
          (if x-labels-p
              (chart-text-width (first (chart-config-x-labels config)))
              0))
         (left-width
          (min (floor (rectangle-width rectangle) 3)
               (max y-label-width
                    (max 0 (- x-label-width
                              (if (chart-config-y-labels config) 1 0))))))
         (y-axis-p (and (chart-config-y-labels config)
                        (< left-width (rectangle-width rectangle))))
         (axis-width (if y-axis-p 1 0))
         (bottom-height (if x-labels-p
                            (min 2 (1- (rectangle-height rectangle)))
                            0)))
    (values (make-rectangle
             :x (+ (rectangle-x rectangle) left-width axis-width)
             :y (rectangle-y rectangle)
             :width (max 0 (- (rectangle-width rectangle) left-width axis-width))
             :height (max 0 (- (rectangle-height rectangle) bottom-height)))
            left-width
            y-axis-p
            x-labels-p)))

(defun draw-time-chart (target rectangle config series
                        &key (legend-series series) top-rows-p)
  (multiple-value-bind (plot-rectangle left-width y-axis-p x-labels-p)
      (chart-plot-rectangle rectangle config)
    (let* ((items (coerce series 'list))
           (theme (chart-config-theme-name config))
           (graph-style (presentation-theme-style theme :graph))
           (background-style (presentation-theme-style theme :general-widget))
           (x-range (%chart-x-range config items)))
      (cl-tty-kit:screen-fill-rect target
                                   (rectangle-x rectangle)
                                   (rectangle-y rectangle)
                                   (rectangle-width rectangle)
                                   (rectangle-height rectangle)
                                   #\Space
                                   :style background-style)
      (when (and (not top-rows-p)
                 (<= (+ (rectangle-y plot-rectangle) (rectangle-height plot-rectangle)) 2))
        (return-from draw-time-chart (values target nil)))
      (when y-axis-p
        (%draw-chart-y-labels target rectangle plot-rectangle config left-width graph-style)
        (%draw-chart-y-axis target plot-rectangle graph-style))
      (when x-labels-p
        (%draw-chart-x-axis target
                            plot-rectangle
                            rectangle
                            config
                            graph-style
                            y-axis-p))
      (when (and x-range
                 (plusp (rectangle-width plot-rectangle))
                 (plusp (rectangle-height plot-rectangle)))
        (%draw-chart-series target plot-rectangle config items x-range))
      (multiple-value-bind (legend-rectangle visible-series)
          (chart-legend-layout plot-rectangle (coerce legend-series 'list) config)
        (when legend-rectangle
          (%draw-chart-legend target legend-rectangle visible-series theme))
        (values target legend-rectangle)))))

(defun %chart-x-range (config series)
  (if (chart-config-x-start config)
      (list (chart-config-x-start config) (chart-config-x-end config))
      (let ((samples
              (loop for item in series append (coerce (chart-series-samples item) 'list))))
        (when samples
          (list (loop for sample in samples
                      minimize (ntop.shared.domain:history-sample-sampled-at sample))
                (loop for sample in samples
                      maximize (ntop.shared.domain:history-sample-sampled-at sample)))))))

(defun %draw-chart-y-labels (target rectangle plot config label-width style)
  (let* ((labels (chart-config-y-labels config))
         (count (length labels))
         (plot-bottom (+ (rectangle-y plot) (rectangle-height plot) -1)))
    (when (plusp (rectangle-height plot))
      (loop for label in labels
            for index from 0
            for offset = (if (= count 1)
                             0
                             (floor (* index (1- (rectangle-height plot)))
                                    (1- count)))
            for y = (- plot-bottom offset)
            do (%write-chart-text target
                                  (rectangle-x rectangle)
                                  y
                                  label
                                  label-width
                                  :right
                                  style)))))

(defun %draw-chart-y-axis (target plot style)
  (let ((x (1- (rectangle-x plot))))
    (loop for y from (rectangle-y plot)
          below (+ (rectangle-y plot) (rectangle-height plot))
          do (cl-tty-kit:screen-write-string target x y "│" :style style))))

(defun %draw-chart-x-axis (target plot rectangle config style y-axis-p)
  (let* ((axis-y (+ (rectangle-y plot) (rectangle-height plot)))
         (axis-x (rectangle-x plot))
         (labels-y (+ (rectangle-y rectangle) (rectangle-height rectangle) -1))
         (labels (chart-config-x-labels config))
         (end-x (+ axis-x (rectangle-width plot))))
    (when (plusp (rectangle-width plot))
      (when (< axis-y labels-y)
        (cl-tty-kit:screen-write-string
         target
         (if y-axis-p (1- axis-x) axis-x)
         axis-y
         "└"
         :style style)
        (loop for x from axis-x below end-x
              do (cl-tty-kit:screen-write-string target x axis-y "─" :style style)))
      (destructuring-bind (left-label right-label) labels
        (%write-chart-text target
                           (rectangle-x rectangle)
                           labels-y
                           left-label
                           (- axis-x (rectangle-x rectangle))
                           :right
                           style)
        (%write-chart-text target
                           axis-x
                           labels-y
                           right-label
                           (rectangle-width plot)
                           :right
                           style)))))

(defun %draw-chart-series (target plot config series x-range)
  (let* ((width (rectangle-width plot))
         (height (rectangle-height plot))
         (dot-marker-p (chart-config-dot-marker-p config))
         (cell-width (if dot-marker-p 1 2))
         (cell-height (if dot-marker-p 1 4))
         (dots (make-array (list (* width cell-width) (* height cell-height))
                           :initial-element 0))
         (styles (make-array (list width height) :initial-element nil)))
    (dolist (item series)
      (%rasterize-chart-series item config x-range dots styles))
    (loop for y below height
          do (loop for x below width
                   for bits = (if dot-marker-p
                                  (aref dots x y)
                                  (%cell-braille-bits dots x y))
                   when (plusp bits)
                     do (cl-tty-kit:screen-write-string
                         target
                         (+ (rectangle-x plot) x)
                         (+ (rectangle-y plot) y)
                         (string (if dot-marker-p #\• (code-char (+ #x2800 bits))))
                         :style (or (aref styles x y)
                                    (presentation-theme-style
                                     (chart-config-theme-name config)
                                     :graph)))))))

(defun %chart-cell-size (dots styles)
  "Return how many dots of DOTS one cell of STYLES spans across and down."
  (values (floor (array-dimension dots 0) (array-dimension styles 0))
          (floor (array-dimension dots 1) (array-dimension styles 1))))

(defun %rasterize-chart-series (series config x-range dots styles)
  (let* ((style (or (chart-series-style series)
                    (presentation-theme-style
                     (chart-config-theme-name config)
                     :graph)))
         (cell-size (multiple-value-list (%chart-cell-size dots styles)))
         (point-arguments (list* config x-range
                                 (append (array-dimensions styles) cell-size)))
         (previous nil))
    (loop for sample across (chart-series-samples series)
          for value = (ntop.shared.domain:history-sample-value sample)
          do (when (and previous value)
               (multiple-value-bind (start-time start-value end-time end-value)
                   (%clip-chart-segment previous sample x-range)
                 (when start-time
                   (multiple-value-bind (x0 y0)
                       (apply #'%chart-point start-time start-value point-arguments)
                     (multiple-value-bind (x1 y1)
                         (apply #'%chart-point end-time end-value point-arguments)
                       (%draw-braille-line dots styles x0 y0 x1 y1 style))))))
             (when value
               (let ((timestamp
                       (ntop.shared.domain:history-sample-sampled-at sample)))
                 (when (<= (first x-range) timestamp (second x-range))
                   (multiple-value-bind (x y)
                       (apply #'%chart-point timestamp value point-arguments)
                     (%set-chart-dot dots styles x y style)))))
             (setf previous (and value sample)))))

(defun %clip-chart-segment (left right x-range)
  (let* ((left-time (ntop.shared.domain:history-sample-sampled-at left))
         (right-time (ntop.shared.domain:history-sample-sampled-at right))
         (start (max left-time (first x-range)))
         (end (min right-time (second x-range))))
    (when (<= start end)
      (values start
              (%interpolate-chart-value left-time
                                        (ntop.shared.domain:history-sample-value left)
                                        right-time
                                        (ntop.shared.domain:history-sample-value right)
                                        start)
              end
              (%interpolate-chart-value left-time
                                        (ntop.shared.domain:history-sample-value left)
                                        right-time
                                        (ntop.shared.domain:history-sample-value right)
                                        end)))))

(defun %interpolate-chart-value (start-time start-value end-time end-value time)
  (if (= start-time end-time)
      end-value
      (+ start-value
         (* (/ (- time start-time) (- end-time start-time))
            (- end-value start-value)))))

(defun %chart-point (timestamp value config x-range width height
                     &optional (cell-width 2) (cell-height 4))
  (let* ((x-span (- (second x-range) (first x-range)))
         (x-ratio (if (zerop x-span)
                      1d0
                      (/ (- timestamp (first x-range)) x-span)))
         (minimum (chart-config-y-min config))
         (maximum (chart-config-y-max config))
         (scaled (%scale-chart-value value (chart-config-y-scale config)))
         (y-ratio (if (= minimum maximum)
                      0d0
                      (/ (- scaled minimum) (- maximum minimum))))
         (x (floor (+ (* (max 0d0 (min 1d0 x-ratio)) (1- (* width cell-width)))
                      0.5d0)))
         (y (floor (+ (* (- 1d0 (max 0d0 (min 1d0 y-ratio)))
                         (1- (* height cell-height)))
                      0.5d0))))
    (values x y)))

(defun %scale-chart-value (value scale)
  (case scale
    (:linear value)
    (:log2 (if (plusp value) (log (float value 1d0) 2d0) 0d0))
    (:log10 (if (plusp value) (log (float value 1d0) 10d0) 0d0))))

(defun %draw-braille-line (dots styles x0 y0 x1 y1 style)
  (let ((delta-x (abs (- x1 x0)))
        (delta-y (abs (- y1 y0))))
    (cond
      ((zerop delta-x)
       (loop for y from (min y0 y1) to (max y0 y1)
             do (%set-chart-dot dots styles x0 y style)))
      ((zerop delta-y)
       (loop for x from (min x0 x1) to (max x0 x1)
             do (%set-chart-dot dots styles x y0 style)))
      ((< delta-y delta-x)
       (let* ((start-x (min x0 x1))
              (start-y (if (<= x0 x1) y0 y1))
              (end-x (max x0 x1))
              (end-y (if (<= x0 x1) y1 y0))
              (step-y (if (< start-y end-y) 1 -1))
              (error (- (* 2 delta-y) delta-x))
              (y start-y))
         (loop for x from start-x to end-x
               do (%set-chart-dot dots styles x y style)
                  (when (> error 0)
                    (incf y step-y)
                    (decf error (* 2 delta-x)))
                  (incf error (* 2 delta-y)))))
      (t
       (let* ((start-y (min y0 y1))
              (start-x (if (<= y0 y1) x0 x1))
              (end-y (max y0 y1))
              (end-x (if (<= y0 y1) x1 x0))
              (step-x (if (< start-x end-x) 1 -1))
              (error (- (* 2 delta-x) delta-y))
              (x start-x))
         (loop for y from start-y to end-y
               do (%set-chart-dot dots styles x y style)
                  (when (> error 0)
                    (incf x step-x)
                    (decf error (* 2 delta-y)))
                  (incf error (* 2 delta-x))))))
    (values)))

(defun %set-chart-dot (dots styles x y style)
  (multiple-value-bind (cell-width cell-height) (%chart-cell-size dots styles)
    (let ((dot-x (floor x cell-width))
          (dot-y (floor y cell-height))
          (bit (aref +braille-dot-bits+ (mod y 4) (mod x 2))))
      (unless (equal (aref styles dot-x dot-y) style)
        (loop for column below cell-width
              do (loop for row below cell-height
                       for cell-x = (+ (* dot-x cell-width) column)
                       for cell-y = (+ (* dot-y cell-height) row)
                       do (setf (aref dots cell-x cell-y) 0)))
        (setf (aref styles dot-x dot-y) style))
      (setf (aref dots x y) 1)
      bit)))

(defun %cell-braille-bits (dots cell-x cell-y)
  (loop for column below 2
        sum (loop for row below 4
                  for x = (+ (* cell-x 2) column)
                  for y = (+ (* cell-y 4) row)
                  when (= 1 (aref dots x y))
                    sum (aref +braille-dot-bits+ row column))))

(defun %draw-chart-legend (target rectangle series theme)
  (let ((style (presentation-theme-style theme :graph-legend)))
    (cl-tty-kit:screen-fill-rect target
                                 (rectangle-x rectangle)
                                 (rectangle-y rectangle)
                                 (rectangle-width rectangle)
                                 (rectangle-height rectangle)
                                 #\Space
                                 :style (presentation-theme-style theme :general-widget))
    (cl-tty-kit:screen-draw-box target
                                (rectangle-x rectangle)
                                (rectangle-y rectangle)
                                (rectangle-width rectangle)
                                (rectangle-height rectangle)
                                :border :single
                                :style style)
    (loop for item in series
          for row from (1+ (rectangle-y rectangle))
          below (+ (rectangle-y rectangle) (rectangle-height rectangle) -1)
          for name = (chart-truncate-text
                      (chart-series-name item)
                      (- (rectangle-width rectangle) 2))
          do (%write-chart-text target
                                (1+ (rectangle-x rectangle))
                                row
                                name
                                (- (rectangle-width rectangle) 2)
                                :left
                                (or (chart-series-style item) style)))))

(defun %write-chart-text (target x y text width alignment style)
  (let* ((visible (chart-clip-text text width))
         (visible-width (chart-text-width visible))
         (draw-x (if (eq alignment :right)
                     (+ x (max 0 (- width visible-width)))
                     x)))
    (when (and (plusp width) (plusp visible-width))
      (cl-tty-kit:screen-write-string target draw-x y visible :style style))))
