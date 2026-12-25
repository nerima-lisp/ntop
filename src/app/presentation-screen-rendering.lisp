(in-package #:ntop.app.presentation)
(defun %screen-chart-config (config series-by-widget widget)
  (let* ((widths (cdr (assoc :graph-window-widths series-by-widget)))
         (width (cdr (assoc widget widths)))
         (timer-running-p
          (member widget
                  (cdr (assoc :running-time-label-timers series-by-widget)))))
    (if width
        (let ((copy
                (ntop.shared.application:copy-application-config config)))
          (setf
           (ntop.shared.application:application-config-time-window-seconds copy)
           width
           (ntop.shared.application:application-config-time-label-timer-running-p
            copy)
           (and timer-running-p t))
          copy)
        config)))

(defun %screen-disk-inputs (series-by-widget snapshot state config selected-p)
  (multiple-value-bind (sort-column sort-order)
      (ntop.app.application:table-sort
       (ntop.app.domain:app-state-widget-v-states state) :disk)
    (values (%screen-state-for-widget state :disk-table)
            (ntop.disk.presentation:make-disk-table-config
             :sort-column sort-column
             :sort-order sort-order
             :title (unless (ntop.shared.application:application-config-basic-p config)
                      " Disks ")
             :show-header-p t
             :empty-message "No data"
             :focused-p selected-p
             :show-scroll-position-p
             (ntop.shared.application:application-config-show-table-scroll-position-p
              config))
            (screen-disk-rows (%screen-series series-by-widget :disks) snapshot))))

(defun %screen-temperature-inputs (snapshot state config selected-p)
  (multiple-value-bind (sort-column sort-order)
      (ntop.app.application:table-sort
       (ntop.app.domain:app-state-widget-v-states state) :temperature)
    (values (%screen-state-for-widget state :temperature-table)
            (ntop.temperature.presentation:make-temperature-table-config
             :sort-column sort-column
             :sort-order sort-order
             :temperature-unit
             (ntop.shared.application:application-config-temperature-unit config)
             :title (unless (ntop.shared.application:application-config-basic-p config)
                      " Temperatures ")
             :show-header-p t
             :empty-message "No data"
             :show-scroll-position-p
             (ntop.shared.application:application-config-show-table-scroll-position-p
              config)
             :focused-p selected-p)
            (and snapshot
                 (ntop.app.domain:collection-snapshot-temperature-sample snapshot)))))

(defun %screen-process-inputs (series-by-widget snapshot state config
                               current-time-unix-seconds selected-p)
  (let* ((sort-state (screen-process-sort-state config state))
         (rows
           (%screen-draw-process-rows snapshot
                                      state
                                      config
                                      sort-state
                                      (%screen-series series-by-widget :process)
                                      current-time-unix-seconds)))
    (multiple-value-bind (table-state table-config)
        (screen-process-widget-config
         snapshot state config
         (or (ntop.shared.application:application-config-expanded-p config)
             (and selected-p
                  (null (ntop.app.application:focused-process-panel state))))
         sort-state)
      (values table-state table-config rows))))

(defun %screen-widget-inputs (widget series-by-widget
                                     snapshot
                                     state
                                     config
                                     unavailability-reasons
                                     &optional current-time-unix-seconds selected-p)
  (case widget
    (:cpu
     (values (%screen-stored-table-state state :cpu)
             config
             (%screen-cpu-series (%screen-series series-by-widget :cpu)
                                 snapshot)))
    (:memory
     (values (%screen-state-for-widget state :memory)
             config
             (list* :percent-p
                    (gethash :basic-memory-percent-p
                             (ntop.app.domain:app-state-widget-v-states state))
                    (%screen-memory-series
                     (%screen-series series-by-widget :memory)
                     snapshot))))
    (:gpu
     (let* ((series (copy-list (%screen-series series-by-widget :gpu)))
            (unavailability-reason
             (ntop.app.application:application-unavailability-reason
              unavailability-reasons
              :gpu)))
       (setf (getf series :unavailability-reason) unavailability-reason)
       (values nil config series)))
    (:basic-table-arrows
     (values nil config
             (append (%screen-basic-table-heading state config)
                     (list (%screen-basic-table-focused-p state)))))
    (:network
     (values (ntop.network.presentation:make-network-presentation-state)
             config
             (%screen-network-series (%screen-series series-by-widget :network)
                                     snapshot)))
    (:disk
     (%screen-disk-inputs series-by-widget snapshot state config selected-p))
    (:disk-io-graph
     (values nil config (%screen-series series-by-widget :disk-io-graph)))
    (:temperature
     (%screen-temperature-inputs snapshot state config selected-p))
    (:temperature-graph
     (values nil config
             (or (%screen-series series-by-widget :temperature-graph)
                 (%screen-series series-by-widget :temperature))))
    (:battery
     (values (%screen-state-for-widget state :battery)
             config
             (or (%screen-series series-by-widget :battery)
                 (and snapshot
                      (ntop.app.domain:collection-snapshot-battery-sample
                       snapshot)))))
    (:process-table
     (%screen-process-inputs series-by-widget snapshot state config
                             current-time-unix-seconds selected-p))))

(defun %screen-old-network-legend-frames (rectangle selected-p)
  (let* ((height (ntop.ui:rectangle-height rectangle))
         (graph-height (max 0 (- height 4))))
    (loop for (y-offset frame-height)
            in (list (list 0 graph-height)
                     (list graph-height (- height graph-height)))
          collect (list (ntop.ui:make-rectangle
                         :x (ntop.ui:rectangle-x rectangle)
                         :y (+ (ntop.ui:rectangle-y rectangle) y-offset)
                         :width (ntop.ui:rectangle-width rectangle)
                         :height frame-height)
                        selected-p
                        nil))))

(defun %screen-draw-expanded-hint (target rectangle style)
  "Write the way out of the expanded view, right aligned, over the top border.

A frame narrower than the hint keeps its tail. A null STYLE keeps the style of
each cell the hint covers."
  (let* ((hint " Esc to go back ")
         (inner (max 0 (- (ntop.ui:rectangle-width rectangle) 2)))
         (length (min inner (length hint)))
         (start (- (length hint) length))
         (x (+ (ntop.ui:rectangle-x rectangle) 1 (- inner length)))
         (y (ntop.ui:rectangle-y rectangle)))
    (when (plusp (ntop.ui:rectangle-height rectangle))
      (dotimes (offset length)
        (cl-tty-kit:screen-write-string
         target (+ x offset) y
         (string (char hint (+ start offset)))
         :style (or style
                    (cl-tty-kit:cell-style
                     (cl-tty-kit:screen-cell target (+ x offset) y))))))))

(defun %screen-basic-table-p (widget config)
  (and (ntop.shared.application:application-config-basic-p config)
       (member widget '(:disk :temperature :battery :process-table) :test #'eq)))

(defun %screen-old-network-legend-p (widget config)
  (and (eq widget :network)
       (not (ntop.shared.application:application-config-basic-p config))
       (ntop.shared.application:application-config-network-use-old-legend-p config)))

(defun %screen-widget-rectangle (widget rectangle body-rectangle sort-layout config)
  "Return where WIDGET draws its content inside the frames around it."
  (let ((basic-table-p (%screen-basic-table-p widget config)))
    (cond
      ((and sort-layout basic-table-p)
       (%screen-inner-rectangle (third sort-layout) t))
      (sort-layout (first sort-layout))
      ((%screen-old-network-legend-p widget config) rectangle)
      ((or basic-table-p
           (not (ntop.shared.application:application-config-basic-p config)))
       (%screen-inner-rectangle body-rectangle basic-table-p))
      (t body-rectangle))))

(defun %screen-widget-frames (widget rectangle body-rectangle sort-layout
                              state config selected-p)
  "Return a rectangle, selection flag and side-borders-only flag for each frame."
  (let* ((basic-p (ntop.shared.application:application-config-basic-p config))
         (expanded-p (ntop.shared.application:application-config-expanded-p config))
         (focused-panel
           (and (eq widget :process-table)
                (ntop.app.application:focused-process-panel state)))
         (body-selected-p (and selected-p (or expanded-p (null focused-panel))))
         (basic-frame-p (and basic-p body-selected-p)))
    (cond
      (sort-layout
       (list*
        (list (fourth sort-layout)
              (and selected-p (or expanded-p (eq focused-panel :process-sort)))
              nil)
        (when (or (not basic-p) basic-frame-p)
          (list (list (third sort-layout) body-selected-p basic-frame-p)))))
      ((%screen-old-network-legend-p widget config)
       (%screen-old-network-legend-frames rectangle body-selected-p))
      ((or (not basic-p) basic-frame-p)
       (list (list body-rectangle body-selected-p basic-frame-p))))))

(defun %screen-draw-widget-content (target widget rectangle external-legend-frame-p
                                    state config series)
  (when (and (not *screen-background-only-p*)
             (plusp (ntop.ui:rectangle-width rectangle))
             (plusp (ntop.ui:rectangle-height rectangle)))
    (if external-legend-frame-p
        (let ((ntop.cpu.presentation:*cpu-legend-external-frame-p* t))
          (ntop.ui:draw-widget widget target rectangle state config series))
        (ntop.ui:draw-widget widget target rectangle state config series))))

(defun %screen-draw-cpu-frames (target graph-frame legend-frame config selection-id)
  (let ((graph-selected-p (eq selection-id :cpu)))
    (%screen-draw-frame target graph-frame config graph-selected-p t)
    (when (and config
               (ntop.shared.application:application-config-cpu-left-legend-p config))
      (%screen-draw-frame target graph-frame config graph-selected-p nil nil t))
    (%screen-draw-frame
     target legend-frame config
     (or (ntop.shared.application:application-config-expanded-p config)
         (eq selection-id :cpu-legend)))))

(defun %screen-widget-areas (widget rectangle cpu-frame-rectangles sort-layout)
  "Return the clickable areas that select WIDGET."
  (flet ((area (rectangle value)
           (ntop.ui:make-clickable-area
            :rectangle rectangle :action :screen-widget :value value)))
    (let ((base (%screen-widget-base widget)))
      (nconc
       (when (and (plusp (ntop.ui:rectangle-width rectangle))
                  (plusp (ntop.ui:rectangle-height rectangle))
                  (member base '(:cpu :memory :network :disks :temperature :process)
                          :test #'eq))
         (if (and (eq widget :cpu) cpu-frame-rectangles)
             (list (area (first cpu-frame-rectangles) :cpu)
                   (area (second cpu-frame-rectangles) :cpu-legend))
             (list (area rectangle base))))
       (when sort-layout
         (list (area (third sort-layout) :process)))))))

(defun %screen-draw-widget (target widget rectangle selected-p state config
                            series-by-widget snapshot unavailability-reasons
                            &optional cpu-frame-rectangles
                              current-time-unix-seconds selection-id)
  (let* ((selection-id
           (or selection-id (and selected-p (%screen-widget-base widget))))
         (widget-selected-p (eq selection-id (%screen-widget-base widget)))
         (process-table-p (eq widget :process-table))
         (body-rectangle
           (if (and process-table-p
                    (ntop.app.application:process-panel-open-p state :process-search))
               (nth-value 0 (screen-process-search-layout rectangle config))
               rectangle))
         (sort-layout
           (when (and process-table-p
                      (ntop.app.application:process-panel-open-p state :process-sort))
             (multiple-value-list
              (%screen-process-sort-layout body-rectangle config))))
         (widget-rectangle
           (%screen-widget-rectangle widget rectangle body-rectangle sort-layout config))
         (frames
           (%screen-widget-frames widget rectangle body-rectangle sort-layout
                                  state config widget-selected-p)))
    (multiple-value-bind (widget-state widget-config widget-series)
        (%screen-widget-inputs widget series-by-widget snapshot state
                               (%screen-chart-config config series-by-widget widget)
                               unavailability-reasons
                               current-time-unix-seconds
                               widget-selected-p)
      (when process-table-p
        (setf widget-config
              (%screen-hold-process-columns
               state config snapshot widget-config widget-series
               (ntop.ui:rectangle-width widget-rectangle))))
      (loop for (frame-rectangle frame-selected-p side-borders-only-p) in frames
            do (%screen-draw-frame target frame-rectangle config frame-selected-p
                                   nil side-borders-only-p))
      (let ((content-areas
              (%screen-draw-widget-content
               target widget widget-rectangle
               (and (eq widget :cpu) cpu-frame-rectangles)
               widget-state widget-config widget-series)))
        (when (and cpu-frame-rectangles
                   (not (ntop.shared.application:application-config-basic-p config)))
          (%screen-draw-cpu-frames target (first cpu-frame-rectangles)
                                   (second cpu-frame-rectangles) config selection-id))
        (when (and (ntop.shared.application:application-config-expanded-p config)
                   (not *screen-background-only-p*))
          (%screen-draw-expanded-hint
           target
           (cond
             (sort-layout (third sort-layout))
             (cpu-frame-rectangles (first cpu-frame-rectangles))
             ((%screen-old-network-legend-p widget config) (first (first frames)))
             (t body-rectangle))
           (unless (member widget '(:process-table :disk :temperature) :test #'eq)
             (screen-style (ntop.shared.application:application-config-theme config)
                           :widget-title))))
        (nconc content-areas
               (%screen-widget-areas widget rectangle cpu-frame-rectangles
                                     sort-layout))))))

(defun draw-application-screen
  (target state config snapshot columns rows unavailability-reasons
   &optional series-by-widget current-time-unix-seconds)
  (flet ((draw-freeze-indicator (height)
           (when (and (plusp height) (> columns 2))
             (let ((text "Frozen, press 'f' to unfreeze"))
               (ntop.ui:draw-table-text target
                                        1
                                        (1- height)
                                        (subseq text 0 (min (length text)
                                                            (- columns 2)))
                                        :selected)))))
    (let* ((mode (screen-layout-mode state config))
           (*screen-background-only-p*
            (or *screen-background-only-p*
                (and (%screen-shown-kill-dialog state) t)))
           (*screen-selection-active-p*
            (or *screen-selection-active-p*
                (eq (ntop.app.domain:app-state-active-dialog state)
                    :process-sort)))
           (render-config (screen-config config mode))
           (*screen-table-theme*
             (ntop.shared.application:application-config-theme render-config))
           (selected-widget
             (%screen-widget-base
              (if (eq mode :basic)
                  (screen-basic-focus state)
                  (ntop.app.domain:app-state-selected-widget state))))
           (paused-p (ntop.app.domain:app-state-paused-p state))
           (content-rows (if paused-p (max 0 (1- rows)) rows))
           (stored-selection-id
             (gethash :screen-selection-id
                      (ntop.app.domain:app-state-widget-v-states state)))
           (selection-id
             (if (or (eq stored-selection-id selected-widget)
                     (and (eq stored-selection-id :cpu-legend)
                          (eq selected-widget :cpu)
                          (screen-cpu-list-height
                           columns content-rows state mode render-config)))
                 stored-selection-id
                 selected-widget))
           (layout-results
             (multiple-value-list
              (screen-layout-placements columns
                                         content-rows
                                         state
                                         mode
                                         snapshot
                                         render-config)))
           (placements (first layout-results))
           (cpu-frames (second layout-results))
           (clickable-areas nil))
      (when (and (eq stored-selection-id :cpu-legend)
                 (eq selection-id :cpu))
        (setf (gethash :screen-selection-id
                       (ntop.app.domain:app-state-widget-v-states state))
              :cpu))
      (dolist (placement placements)
        (let* ((layout-widget (car placement))
               (rectangle (cdr placement))
               (widget (%screen-layout-widget layout-widget state)))
          (when (and widget
                     (or (not (eq mode :default))
                         (%screen-widget-fits-p rectangle)))
            (setf clickable-areas
                  (nconc clickable-areas
                         (%screen-draw-widget target
                                              widget
                                              rectangle
                                              (eq (%screen-widget-base layout-widget)
                                                  selection-id)
                                              state
                                              render-config
                                              series-by-widget
                                              snapshot
                                              unavailability-reasons
                                              (and (eq layout-widget :cpu)
                                                   cpu-frames)
                                              current-time-unix-seconds
                                              selection-id))))))
      (setf clickable-areas
            (nconc clickable-areas
                   (%screen-draw-active-process-modal target
                                                      state
                                                      render-config
                                                      snapshot
                                                      columns
                                                      content-rows)))
      (when (and paused-p
                 (not (member (ntop.app.domain:app-state-active-dialog state)
                              '(:process-kill :help :help-search) :test #'eq)))
        (draw-freeze-indicator rows))
      clickable-areas)))
