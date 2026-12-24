(in-package #:ntop.test)

(cl-weave:describe "application screen config modes"
                   (cl-weave:it
                    "uses a basic config with the default application state"
                    (let* ((*wp12b-screen-widget-calls* nil)
                           (*wp12b-screen-recording-p* t)
                           (config (%wp12b-screen-config)))
                      (setf
                       (ntop.shared.application:application-config-basic-p
                        config)
                       t)
                      (%wp12b-screen-render 80 24 :config config)
                      (cl-weave:expect
                       (not
                       (null
                        (member :basic-table-arrows
                                *wp12b-screen-widget-calls*
                                :key (function first)
                                :test (function eq))))
                       :to-be
                       t)
                      (let* ((*wp12b-screen-widget-calls* nil)
                             (*wp12b-screen-recording-p* t)
                             (state (ntop.app.domain:make-app-state))
                             (baseline-config (%wp12b-screen-config))
                             (expanded-config (%wp12b-screen-config))
                             (snapshot (%wp12b-screen-fixture-snapshot))
                             (baseline-screen (cl-tty-kit:make-screen 80 24))
                             (expanded-screen (cl-tty-kit:make-screen 80 24)))
                        (setf
                         (ntop.shared.application:application-config-basic-p
                          baseline-config)
                         t
                         (ntop.shared.application:application-config-hide-average-cpu-p
                          baseline-config)
                         t
                         (ntop.shared.application:application-config-network-show-packets-p
                          baseline-config)
                         nil
                         (ntop.shared.application:application-config-basic-p
                          expanded-config)
                         t
                         (ntop.shared.application:application-config-hide-average-cpu-p
                          expanded-config)
                         nil
                         (ntop.shared.application:application-config-network-show-packets-p
                          expanded-config)
                         t)
                        (ntop.app.presentation:draw-application-screen
                         baseline-screen state baseline-config snapshot 80 24 nil)
                        (let ((baseline-memory
                                (find :memory *wp12b-screen-widget-calls*
                                      :key (function first) :test (function eq)))
                              (baseline-cpu
                                (find :cpu *wp12b-screen-widget-calls*
                                      :key (function first) :test (function eq))))
                          (setf *wp12b-screen-widget-calls* nil)
                          (ntop.app.presentation:draw-application-screen
                           expanded-screen state expanded-config snapshot 80 24 nil)
                          (let ((expanded-memory
                                  (find :memory *wp12b-screen-widget-calls*
                                        :key (function first) :test (function eq)))
                                (expanded-cpu
                                  (find :cpu *wp12b-screen-widget-calls*
                                        :key (function first) :test (function eq))))
                            (cl-weave:expect
                             (> (ntop.ui:rectangle-height (second expanded-memory))
                                (ntop.ui:rectangle-height (second baseline-memory)))
                             :to-be t)
                            (cl-weave:expect
                             (> (ntop.ui:rectangle-height (second expanded-cpu))
                                (ntop.ui:rectangle-height (second baseline-cpu)))
                             :to-be t))))))
                   (cl-weave:it
                    "selects alternate GPU, temperature, battery and disk graph views"
                    (dolist (case '((:memory :gpu :gpu :memory)
                                   (:temperature :temperature-graph
                                                 :temperature-graph :temperature)
                                   (:temperature :temperature :temperature
                                                 :temperature-graph)
                                   (:temperature :battery :battery :temperature)
                                   (:disks :disk-io-graph :disk-io-graph :disks)))
                      (destructuring-bind (base view expected default-widget) case
                        (let* ((state (ntop.app.domain:make-app-state
                                       :selected-widget base))
                               (temperature-series
                                 (and (eq base :temperature)
                                      (list (ntop.ui:make-chart-series
                                             :name "CPU" :samples
                                             (%wp12b-screen-history '(40 50))))))
                               (*wp12b-screen-widget-calls* nil)
                               (*wp12b-screen-recording-p* t)
                               (reasons (and (eq view :gpu)
                                     (ntop.app.application::%make-application-unavailability-reasons
                                      :gpu :not-present))))
                          (setf (gethash base
                                         (ntop.app.domain:app-state-widget-v-states
                                          state))
                                view)
                          (%wp12b-screen-render
                           80 24 :state state
                           :series (and temperature-series
                                        (list (cons :temperature temperature-series)))
                           :unavailability-reasons reasons)
                          (cl-weave:expect
                           (not (null (member expected
                                              *wp12b-screen-widget-calls*
                                              :key #'first :test #'eq)))
                           :to-be t)
                          (cl-weave:expect
                           (member default-widget *wp12b-screen-widget-calls*
                                   :key #'first :test #'eq)
                           :to-be nil)
                          (when (member view '(:temperature :temperature-graph)
                                        :test #'eq)
                            (let ((input (third (find expected
                                                      *wp12b-screen-widget-calls*
                                                      :key #'first :test #'eq))))
                              (cl-weave:expect
                               (if (eq view :temperature-graph)
                                   (eq input temperature-series)
                                   (typep input
                                          'ntop.temperature.domain:temperature-sample))
                               :to-be t)))
                          (when (eq view :gpu)
                            (cl-weave:expect
                             (getf (third (find :gpu
                                                *wp12b-screen-widget-calls*
                                                :key #'first :test #'eq))
                                   :unavailability-reason)
                             :to-equal :not-present))))))
                   (cl-weave:it
                    "uses expanded layout from state and preserves table state"
                    (let* ((state
                             (ntop.app.domain:make-app-state
                              :selected-widget :cpu
                              :expanded-p t))
                           (config (%wp12b-screen-config))
                           (stored
                             (ntop.ui:make-table-state :selected-index 3))
                           (*wp12b-screen-widget-calls* nil)
                           (*wp12b-screen-recording-p* t))
                      (setf (gethash :cpu
                                     (ntop.app.domain:app-state-widget-v-states
                                      state))
                            stored)
                      (cl-weave:expect
                       (ntop.app.presentation::%screen-layout-mode state config)
                       :to-be :expanded)
                      (%wp12b-screen-render 80 24 :state state :config config)
                      (let ((call
                             (find :cpu *wp12b-screen-widget-calls*
                                   :key (function first)
                                   :test (function eq))))
                        (cl-weave:expect (fourth call) :to-be stored))))
                   (cl-weave:it
                    "leaves the view that --expanded started when Escape is pressed"
                    (let ((config (%wp12b-screen-config)))
                      (setf (ntop.shared.application:application-config-expanded-p
                             config)
                            t)
                      (let ((state
                              (ntop.app.infrastructure::%startup-app-state config)))
                        (cl-weave:expect
                         (ntop.app.presentation::%screen-layout-mode state config)
                         :to-be :expanded)
                        (let ((next-state
                                (ntop.app.application::transition-application-state
                                 state
                                 (ntop.app.domain:make-app-action
                                  :kind :dialog :value :clear-expanded))))
                          (cl-weave:expect
                           (ntop.app.presentation::%screen-layout-mode
                            next-state config)
                           :to-be :default)))))
                   (cl-weave:it-each
                    ((:cpu 68) (:process 80) (:disks 80) (:temperature 80)
                     (:memory 80) (:network 80))
                    "shows the way back on the border of an expanded ~A"
                    (widget frame-width)
                    (flet ((top-row (expanded-p)
                             (multiple-value-bind (areas screen)
                                 (%wp12b-screen-render
                                  80 24
                                  :state (ntop.app.domain:make-app-state
                                          :selected-widget widget
                                          :expanded-p expanded-p))
                               (declare (ignore areas))
                               (cl-tty-kit:screen-row-string screen 0))))
                      (cl-weave:expect
                       (search " Esc to go back ┐" (top-row t))
                       :to-be (- frame-width 17))
                      (cl-weave:expect
                       (search "Esc to go back" (top-row nil))
                       :to-be nil)))
                   (cl-weave:it-each
                    ((24 "┌ Proce Esc to go back ┐")
                     (18 "┌ Esc to go back ┐")
                     (16 "┌sc to go back ┐")
                     (12 "┌o go back ┐"))
                    "overlays the way back on a ~A column frame as btm does"
                    (columns expected)
                    (multiple-value-bind (areas screen)
                        (%wp12b-screen-render
                         columns 12
                         :state (ntop.app.domain:make-app-state :expanded-p t))
                      (declare (ignore areas))
                      (cl-weave:expect (cl-tty-kit:screen-row-string screen 0)
                                       :to-equal expected)))
                   (cl-weave:it-each
                    ((:process :highlighted-border) (:memory :widget-title))
                    "colors the way back of an expanded ~A as ~A"
                    (widget role)
                    (multiple-value-bind (areas screen)
                        (%wp12b-screen-render
                         80 24
                         :state (ntop.app.domain:make-app-state
                                 :selected-widget widget :expanded-p t))
                      (declare (ignore areas))
                      (cl-weave:expect
                       (cl-tty-kit:cell-style
                        (cl-tty-kit:screen-cell screen 64 0))
                       :to-equal
                       (ntop.ui:presentation-theme-style :default role))))
                   (cl-weave:it
                    "applies saved process, memory, GPU, command grouping, and tree modes"
                    (let* ((fixture (%wp12b-screen-fixture-snapshot))
                           (records
                            (ntop.process.domain:process-sample-processes
                             (ntop.app.domain:collection-snapshot-process-sample fixture)))
                           (worker
                            (ntop.process.domain:make-process-record :pid
                                                                     101
                                                                     :ppid
                                                                     1
                                                                     :name
                                                                     "worker"
                                                                     :command
                                                                     "alpha --serve"
                                                                     :ps-fallback-cpu-percent
                                                                     9d0))
                           (snapshot
                             (ntop.app.domain:make-collection-snapshot
                              :sampled-at 3d0
                              :gpu-sample
                              (ntop.gpu.domain:make-gpu-sample
                               :sampled-at 3d0
                               :devices
                               (list
                                (ntop.gpu.domain:make-gpu-device
                                 :name "GPU"
                                 :memory-total-bytes 500)
                                (ntop.gpu.domain:make-gpu-device :name "Unknown")))
                              :process-sample
                              (ntop.process.domain:make-process-sample
                               :sampled-at 3d0
                               :processes (append records (list worker)))))
                           (config
                            (ntop.shared.application:make-application-config
                             :process-default-memory-value-p
                             t
                             :process-default-grouped-p
                             t
                             :process-show-command-p
                             t
                             :process-sort-column
                             :pid
                             :process-sort-order
                             :ascending))
                           (state (ntop.app.domain:make-app-state :selected-widget :process))
                           (states (ntop.app.domain:app-state-widget-v-states state))
                           (table (ntop.ui:make-table-state :selected-index 0))
                           (sort-state
                            (ntop.process.domain:make-process-sort-state :key
                                                                         :pid
                                                                         :order
                                                                         :ascending
                                                                         :memory-mode
                                                                         :bytes)))
                      (setf (gethash :process states) table
                            (gethash :process-sort-state states) sort-state)
                      (cl-weave:expect
                       (ntop.app.presentation::%screen-process-sort-state config state)
                       :to-be
                       sort-state)
                      (multiple-value-bind (saved-state table-config)
                          (ntop.app.presentation::%screen-process-widget-config snapshot
                                                                                state
                                                                                config
                                                                                t
                                                                                sort-state)
                        (cl-weave:expect saved-state :to-be table)
                        (cl-weave:expect
                         (ntop.process.presentation:process-table-config-memory-mode table-config)
                         :to-be
                         :bytes)
                        (cl-weave:expect
                         (ntop.process.presentation:process-table-config-gpu-available-p
                          table-config)
                         :to-be
                         t))
                      (multiple-value-bind (pids name)
                          (ntop.app.presentation::resolve-selected-process-targets state
                                                                                  config
                                                                                  snapshot
                                                                                  nil)
                        (cl-weave:expect pids :to-equal (list 100 101))
                        (cl-weave:expect name :to-equal "alpha"))
                      (setf (ntop.shared.application:application-config-process-default-tree-p
                             config) t
                            (ntop.shared.application:application-config-process-default-grouped-p
                             config) nil)
                      (multiple-value-bind (rows raw-rows)
                          (ntop.app.presentation::%screen-process-rows snapshot
                                                                       state
                                                                       config
                                                                       sort-state
                                                                       nil)
                        (declare (ignore raw-rows))
                        (cl-weave:expect (ntop.process.domain:process-tree-entry-p (first rows))
                                         :to-be
                                         t))
                      (multiple-value-bind (pids name)
                          (ntop.app.presentation::resolve-selected-process-targets state
                                                                                  config
                                                                                  snapshot
                                                                                  nil)
                        (cl-weave:expect (length pids) :to-be 1)
                        (cl-weave:expect (not (null name)) :to-be t))
                      (setf (ntop.shared.application:application-config-disable-gpu-p config) t)
                      (multiple-value-bind (saved-state table-config)
                          (ntop.app.presentation::%screen-process-widget-config snapshot
                                                                                state
                                                                                config
                                                                                t
                                                                                sort-state)
                        (declare (ignore saved-state))
                        (cl-weave:expect
                         (ntop.process.presentation:process-table-config-gpu-available-p
                          table-config)
                         :to-be
                         nil))
                      (cl-weave:expect
                       (ntop.app.presentation::%screen-process-gpu-memory-total snapshot)
                       :to-be
                       500)
                      (cl-weave:expect (ntop.app.presentation::%screen-process-gpu-memory-total nil)
                                       :to-be
                                       nil)))
                   (cl-weave:it
                    "falls back from invalid saved views and skips empty rectangles"
                    (let* ((state (ntop.app.domain:make-app-state :selected-widget :memory))
                           (states (ntop.app.domain:app-state-widget-v-states state))
                           (target (cl-tty-kit:make-screen 2 2))
                           (config (ntop.shared.application:make-application-config)))
                      (dolist (case (list (list :memory :unknown-view :memory)
                                          (list :temperature :unknown-view :temperature)
                                          (list :disks :unknown-view :disks)))
                        (destructuring-bind (widget view expected) case
                          (setf (gethash widget states) view)
                          (cl-weave:expect
                           (ntop.app.presentation::%screen-effective-widget widget state)
                           :to-equal expected)))
                      (cl-weave:expect
                       (assoc :cpu-legend
                              (ntop.app.presentation::%screen-layout-placements
                               1 24 state :default))
                       :to-be nil)
                      (dolist (dimensions (list (list 0 2) (list 2 0)))
                        (cl-weave:expect
                         (ntop.app.presentation::%screen-draw-frame
                          target
                          (ntop.ui:make-rectangle :x 0 :y 0
                                                  :width (first dimensions)
                                                  :height (second dimensions))
                          config nil)
                         :to-be nil))
                      (cl-weave:expect
                       (ntop.app.presentation::%screen-draw-widget
                        target :basic-table-arrows
                        (ntop.ui:make-rectangle :x 0 :y 0 :width 2 :height 2)
                        nil state config nil nil nil)
                       :to-equal nil))))

(cl-weave:describe "frozen screen layout"
  (cl-weave:it
   "reserves a styled bottom row like btm 0.14.9 (src/canvas.rs:74-100)"
   (let* ((rows 24)
          (footer-y (1- rows))
          (config (%wp12b-screen-config))
          (*wp12b-screen-widget-calls* nil)
          (*wp12b-screen-recording-p* t)
          (frozen-text "Frozen, press 'f' to unfreeze")
          (state (ntop.app.domain:make-app-state :paused-p t)))
     (setf (ntop.shared.application:application-config-theme config) :gruvbox)
     (multiple-value-bind (areas screen output)
         (%wp12b-screen-render 80 rows :state state :config config)
       (declare (ignore areas))
       (cl-weave:expect (not (null *wp12b-screen-widget-calls*)) :to-be t)
       (cl-weave:expect
        (every
         (lambda (call)
           (let ((rectangle (second call)))
             (<= (+ (ntop.ui:rectangle-y rectangle)
                    (ntop.ui:rectangle-height rectangle))
                 footer-y)))
         *wp12b-screen-widget-calls*)
        :to-be t)
       (cl-weave:expect (not (null (search frozen-text output))) :to-be t)
       (cl-weave:expect
        (coerce
         (loop for x from 1 below (+ 1 (length frozen-text))
               collect (cl-tty-kit:cell-char
                        (cl-tty-kit:screen-cell screen x footer-y)))
         'string)
        :to-equal frozen-text)
       (cl-weave:expect
        (cl-tty-kit:cell-char (cl-tty-kit:screen-cell screen 0 footer-y))
        :to-be
        #\Space)
       (cl-weave:expect
        (cl-tty-kit:cell-style (cl-tty-kit:screen-cell screen 1 footer-y))
        :to-equal
        (if (ntop.app.presentation::%screen-no-color-p)
            nil
            (ntop.ui:presentation-theme-style :gruvbox :selected-text))))
     (let* ((rows 6)
            (footer-y (1- rows))
            (*wp12b-screen-widget-calls* nil)
            (state (ntop.app.domain:make-app-state
                    :paused-p t :active-dialog :process-search)))
       (multiple-value-bind (areas screen output)
           (%wp12b-screen-render 80 rows :state state :config config)
         (declare (ignore areas))
         (let* ((call (find :process-search
                            *wp12b-screen-widget-calls*
                            :key #'first :test #'eq))
                (rectangle (second call)))
           (cl-weave:expect (not (null call)) :to-be t)
           (let* ((mode (ntop.app.presentation::%screen-layout-mode state config))
                  (placements
                   (ntop.app.presentation::%screen-layout-placements
                    80 footer-y state mode nil
                    (ntop.app.presentation::%screen-config config mode)))
                  (process-rectangle (cdr (assoc :process placements))))
             (cl-weave:expect
              (ntop.ui:rectangle-height rectangle)
              :to-equal
              (min (if (eq mode :basic) 3 5)
                   (ntop.ui:rectangle-height process-rectangle))))
           (cl-weave:expect
            (+ (ntop.ui:rectangle-y rectangle)
               (ntop.ui:rectangle-height rectangle))
            :to-equal footer-y)
           (cl-weave:expect (not (null (search "Frozen, press 'f' to unfreeze"
                                               output)))
                            :to-be t)
           (cl-weave:expect
            (cl-tty-kit:cell-char (cl-tty-kit:screen-cell screen 1 footer-y))
            :to-be
            #\F)))))))
