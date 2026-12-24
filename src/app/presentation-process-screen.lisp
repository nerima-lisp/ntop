(in-package #:ntop.app.presentation)
(declaim (ftype function ntop.app.application::%reconcile-process-row-selection))

(defparameter *process-sort-shared-columns*
  '((:pid . :count) (:count . :pid) (:name . :command) (:command . :name)))

(defun %screen-default-process-sort (config display)
  "Return the sort key DISPLAY starts with and its order, or NIL for the key's default."
  (let* ((tree-p (ntop.process.domain:process-display-tree display))
         (options
           (ntop.process.presentation:process-table-sort-options
            (ntop.process.presentation:make-process-table-config
             :grouped-p (ntop.process.domain:process-display-grouped-p display)
             :grouped-by-tab-p
             (ntop.process.domain:process-display-grouped-by-tab-p display)
             :show-command-p (ntop.process.domain:process-display-command-p display)
             :gpu-available-p t
             :column-ids
             (ntop.shared.application:application-config-process-columns config))))
         (configured
           (ntop.shared.application:application-config-process-sort-column config)))
    (flet ((shown (key)
             (car (assoc key options :test #'eq))))
      (let ((key (or (shown configured)
                     (shown (cdr (assoc configured *process-sort-shared-columns*
                                        :test #'eq))))))
        (if key
            (values key
                    (ntop.shared.application:application-config-process-sort-order
                     config))
            (values (or (shown (if tree-p :pid :cpu-percent))
                        (car (first options)))
                    nil))))))

(defun %screen-process-sort-state (config &optional state)
  (let ((stored
          (and state
               (gethash :process-sort-state
                        (ntop.app.domain:app-state-widget-v-states state))))
        (display (ntop.app.application:shown-process-display state config)))
    (if (typep stored 'ntop.process.domain:process-sort-state)
        stored
        (multiple-value-bind (key order) (%screen-default-process-sort config display)
          (ntop.process.domain:make-process-sort-state
           :key key
           :order order
           :memory-mode (ntop.process.domain:process-display-memory-mode display))))))
(defun %screen-process-search-layout (rectangle config)
  (let* ((basic-p
           (ntop.shared.application:application-config-basic-p config))
         (x (ntop.ui:rectangle-x rectangle))
         (y (ntop.ui:rectangle-y rectangle))
         (width (ntop.ui:rectangle-width rectangle))
         (height (ntop.ui:rectangle-height rectangle))
         (search-height (min height (if basic-p 3 5)))
         (body-height (- height search-height)))
    (values
     (ntop.ui:make-rectangle :x x :y y :width width :height body-height)
     (ntop.ui:make-rectangle :x x :y (+ y body-height)
                             :width width :height search-height))))
(defun %screen-process-sort-layout (rectangle config)
  (let* ((basic-p
           (ntop.shared.application:application-config-basic-p config))
         (x (ntop.ui:rectangle-x rectangle))
         (y (ntop.ui:rectangle-y rectangle))
         (width (ntop.ui:rectangle-width rectangle))
         (height (ntop.ui:rectangle-height rectangle))
         (menu-width (min 11 width))
         (menu-pane
           (ntop.ui:make-rectangle :x x :y y
                                   :width menu-width :height height))
         (table-pane
           (ntop.ui:make-rectangle :x (+ x menu-width) :y y
                                   :width (- width menu-width) :height height))
         (table-rectangle
           (if basic-p table-pane (%screen-inner-rectangle table-pane)))
         (menu-rectangle
           (ntop.ui:make-rectangle :x (1+ x)
                               :y (1+ y)
                               :width (max 0 (- menu-width 2))
                               :height (max 0 (- height 2)))))
    (values table-rectangle menu-rectangle table-pane menu-pane)))

(defun %screen-process-widget-config (snapshot state config selected-p sort-state)
  (let* ((gpu-sample
          (and snapshot
               (ntop.app.domain:collection-snapshot-gpu-sample snapshot)))
         (gpu-devices
          (and gpu-sample (ntop.gpu.domain:gpu-sample-devices gpu-sample)))
         (process-sample
          (and snapshot
               (ntop.app.domain:collection-snapshot-process-sample snapshot)))
         (processes
          (and process-sample
               (ntop.process.domain:process-sample-processes process-sample)))
         (gpu-available-p
          (and
           (not
            (ntop.shared.application:application-config-disable-gpu-p config))
           gpu-devices))
         (process-state
          (gethash :process (ntop.app.domain:app-state-widget-v-states state)))
         (table-state
          (if (typep process-state (quote ntop.ui:table-state))
              process-state
              (ntop.ui:make-table-state
               :selected-index 0
               :scroll-offset (ntop.app.domain:app-state-scroll-offset state))))
         (display (ntop.app.application:shown-process-display state config))
         (show-scroll-position-p
          (ntop.shared.application:application-config-show-table-scroll-position-p
           config))
         (column-ids
          (ntop.shared.application:application-config-process-columns config)))
    (values table-state
            (ntop.process.presentation:make-process-table-config
             :sort-state sort-state
             :grouped-p (ntop.process.domain:process-display-grouped-p display)
             :grouped-by-tab-p
             (ntop.process.domain:process-display-grouped-by-tab-p display)
             :show-command-p (ntop.process.domain:process-display-command-p display)
             :memory-mode (ntop.process.domain:process-display-memory-mode display)
             :name-share (ntop.process.domain:process-display-name-share display)
             :gpu-available-p (not (null gpu-available-p))
             :focused-p selected-p
             :show-scroll-position-p show-scroll-position-p
             :basic-p
             (ntop.shared.application:application-config-basic-p config)
             :column-ids column-ids
             :empty-message (if processes nil "No data")))))

(defun %screen-ungrouped-process-rows
    (snapshot config previous-sample current-time-unix-seconds hide-kernel-threads-p)
  (let* ((sample
           (and snapshot
                (ntop.app.domain:collection-snapshot-process-sample snapshot)))
         (cpu-sample
           (and snapshot
                (ntop.app.domain:collection-snapshot-cpu-sample snapshot)))
         (cpu-capacity
           (max 1
                (length
                 (and cpu-sample
                      (ntop.cpu.domain:cpu-sample-core-values cpu-sample)))))
         (memory-sample
           (and snapshot
                (ntop.app.domain:collection-snapshot-memory-sample snapshot)))
         (memory-total
           (and memory-sample
                (ntop.memory.domain:memory-sample-ram-total-bytes memory-sample)))
         (gpu-memory-total (%screen-process-gpu-memory-total snapshot))
         (unnormalized-p
           (ntop.shared.application:application-config-unnormalized-cpu-p config))
         (current-usage-p
           (ntop.shared.application:application-config-current-usage-p config))
         (system-cpu-percent
           (and cpu-sample
                (ntop.cpu.domain:cpu-sample-average-usage-percent cpu-sample))))
    (loop for record in (and sample
                             (ntop.process.domain:process-sample-processes sample))
          for pid = (ntop.process.domain:process-record-pid record)
          for row = (and pid
                         (not (and hide-kernel-threads-p
                                   (eq (ntop.process.domain:process-record-kernel-thread-p
                                        record)
                                       t)))
                         (ntop.process.domain:process-row-from-samples
                          previous-sample sample pid
                          :cpu-capacity cpu-capacity
                          :memory-total-bytes memory-total
                          :gpu-memory-total-bytes gpu-memory-total
                          :current-time-unix-seconds current-time-unix-seconds
                          :unnormalized-p unnormalized-p
                          :current-usage-p current-usage-p
                          :active-system-cpu-fraction
                          (and system-cpu-percent (/ system-cpu-percent 100))))
          when row
            collect row)))

(defun %screen-process-search-predicate (state)
  (let ((field (gethash :process-search
                        (ntop.app.domain:app-state-widget-v-states state))))
    (and field
         (ntop.process.application:process-search-state-predicate
          (ntop.process.presentation:process-search-field-state-application-state
           field)))))

(defun %screen-arrange-process-rows
    (rows matching-rows predicate display sort-state)
  "Arrange MATCHING-ROWS, the ROWS that satisfy PREDICATE.
A tree is built from all ROWS so that it can keep the relatives of a match."
  (flet ((sorted (rows)
           (ntop.process.domain:sort-process-domain-rows rows sort-state)))
    (let ((tree (ntop.process.domain:process-display-tree display)))
      (cond
        (tree
         (let ((roots (ntop.process.domain:build-process-tree
                       (sorted rows) sort-state)))
           (ntop.process.domain:process-tree-visible-rows
            (if predicate
                (ntop.process.domain:filter-process-tree roots predicate)
                roots)
            tree)))
        ((ntop.process.domain:process-display-grouped-p display)
         (sorted
          (ntop.process.domain:group-process-domain-rows
           matching-rows
           (if (ntop.process.domain:process-display-command-p display)
               :command
               :name))))
        (t (sorted matching-rows))))))

(defun %screen-process-rows-inputs (snapshot state config sort-state previous-sample)
  "Return what, apart from the clock, the process rows are arranged from."
  (list snapshot previous-sample
        (ntop.shared.application:application-config-unnormalized-cpu-p config)
        (%screen-process-search-predicate state)
        (ntop.app.application:shown-process-display state config)
        sort-state))

(defun %screen-same-process-rows-inputs-p (left right)
  (destructuring-bind (snapshot previous unnormalized-p predicate display sort-state) left
    (destructuring-bind
        (snapshot* previous* unnormalized-p* predicate* display* sort-state*)
        right
      (and (eq snapshot snapshot*)
           (eq previous previous*)
           (eq unnormalized-p unnormalized-p*)
           (eq predicate predicate*)
           (equalp display display*)
           (equalp sort-state sort-state*)))))

(defun %screen-process-rows (snapshot state config sort-state process-series
                                      &optional current-time-unix-seconds)
  "Return the shown rows, then the row of each process that they stand for."
  (let* ((predicate (%screen-process-search-predicate state))
         (display (ntop.app.application:shown-process-display state config))
         (rows (%screen-ungrouped-process-rows
                snapshot config (getf process-series :previous-sample)
                current-time-unix-seconds
                (ntop.process.domain:process-display-kernel-threads-hidden-p display)))
         (matching-rows (if predicate (remove-if-not predicate rows) rows))
         (displayed-rows
           (%screen-arrange-process-rows
            rows
            matching-rows
            predicate
            display
            sort-state)))
    (multiple-value-bind (table-state table-config)
        (%screen-process-widget-config
         snapshot state config
         (eq (ntop.app.domain:app-state-selected-widget state) :process)
         sort-state)
      (declare (ignore table-state))
      (ntop.app.application::%reconcile-process-row-selection
       state displayed-rows table-config))
    (values displayed-rows matching-rows)))

(defun %screen-draw-process-rows (snapshot state config sort-state process-series
                                  &optional current-time-unix-seconds)
  "Return the rows to draw and keep them for the row movements that follow."
  (multiple-value-bind (rows matching-rows)
      (%screen-process-rows snapshot state config sort-state process-series
                            current-time-unix-seconds)
    (setf (gethash :process-shown-rows (ntop.app.domain:app-state-widget-v-states state))
          (cons (%screen-process-rows-inputs
                 snapshot state config sort-state
                 (getf process-series :previous-sample))
                (list rows matching-rows)))
    rows))

(defun %screen-process-rows-to-move-in
    (snapshot state config sort-state process-series)
  "Return what %SCREEN-PROCESS-ROWS returned for the draw on the screen, or build it
anew when an input changed. The clock is not an input, so a movement or a kill acts on
the rows the user sees."
  (let ((drawn (gethash :process-shown-rows
                        (ntop.app.domain:app-state-widget-v-states state))))
    (if (and drawn
             (%screen-same-process-rows-inputs-p
              (car drawn)
              (%screen-process-rows-inputs
               snapshot state config sort-state
               (getf process-series :previous-sample))))
        (values-list (cdr drawn))
        (%screen-process-rows snapshot state config sort-state process-series))))

(defun %screen-process-gpu-memory-total (snapshot)
  (let* ((sample
          (and snapshot
               (ntop.app.domain:collection-snapshot-gpu-sample snapshot)))
         (devices (and sample (ntop.gpu.domain:gpu-sample-devices sample)))
         (total
          (loop for device in devices
                for bytes = (ntop.gpu.domain:gpu-device-memory-total-bytes
                             device)
                when bytes
                  sum bytes)))
    (and (plusp total) total)))
(defun resolve-selected-process-targets
    (state config snapshot previous-process-sample)
  (let ((sort-state (%screen-process-sort-state config state)))
    (multiple-value-bind (displayed-rows matching-rows)
        (%screen-process-rows-to-move-in
         snapshot
         state
         config
         sort-state
         (list :previous-sample previous-process-sample))
      (ntop.app.application::%reconcile-process-row-selection
       state displayed-rows
       (nth-value 1 (%screen-process-widget-config
                     snapshot state config t sort-state)))
      (multiple-value-bind (table-state table-config)
          (%screen-process-widget-config snapshot
                                         state
                                         config
                                         t
                                         sort-state)
        (let* ((selected-index
                (ntop.ui:table-state-selected-index table-state))
               (selected
                (nth selected-index displayed-rows))
               (row
                (if (and selected
                         (ntop.process.domain:process-tree-entry-p selected))
                    (ntop.process.domain:process-tree-entry-row selected)
                    selected))
               (grouped-p
                (ntop.process.presentation:process-table-config-grouped-p
                 table-config))
               (show-command-p
                (ntop.process.presentation:process-table-config-show-command-p
                 table-config))
               (group-value
                (and row
                     (if show-command-p
                         (ntop.process.domain:process-row-command row)
                         (ntop.process.domain:process-row-name row))))
               (pids
                (when row
                  (if grouped-p
                      (loop for candidate in matching-rows
                            for candidate-key =
                              (if show-command-p
                                  (ntop.process.domain:process-row-command
                                   candidate)
                                  (ntop.process.domain:process-row-name
                                   candidate))
                            when (equal candidate-key group-value)
                              collect
                                (ntop.process.domain:process-row-pid
                                 candidate))
                      (list (ntop.process.domain:process-row-pid row)))))
               (name
                (and row (ntop.process.domain:process-row-name row))))
          (values pids name))))))
(defun %screen-draw-process-sort-panel (target state config snapshot rectangle)
  (multiple-value-bind (table-rectangle menu-rectangle table-pane menu-pane)
      (%screen-process-sort-layout rectangle config)
    (declare (ignore table-rectangle table-pane))
    (multiple-value-bind (table-state process-config)
        (%screen-process-widget-config
         snapshot state config
         (or (ntop.shared.application:application-config-expanded-p config)
             (eq (ntop.app.application::focused-process-panel state)
                 :process-sort))
         (%screen-process-sort-state config state))
      (declare (ignore table-state))
      (let ((stored-state
              (gethash :process-sort
                       (ntop.app.domain:app-state-widget-v-states state))))
        (cons
         (ntop.ui:make-clickable-area
          :rectangle menu-pane :action :process-panel :value :process-sort)
         (ntop.ui:draw-widget
          :process-sort-menu target menu-rectangle
          (if (typep stored-state 'ntop.ui:table-state)
              stored-state
              (ntop.process.presentation:make-process-sort-menu-state
               process-config))
          process-config nil))))))

(defun %screen-draw-process-search-panel (target state config rectangle)
  (cons
   (ntop.ui:make-clickable-area
    :rectangle rectangle :action :process-panel :value :process-search)
   (ntop.ui:draw-widget
    :process-search target rectangle
    (gethash :process-search (ntop.app.domain:app-state-widget-v-states state))
    config nil)))

(defun %screen-draw-process-panels (target state config snapshot columns rows)
  (let* ((search-p
           (ntop.app.application::process-panel-open-p state :process-search))
         (sort-p
           (ntop.app.application::process-panel-open-p state :process-sort))
         (mode (%screen-layout-mode state config))
         (placement
           (and (or search-p sort-p)
                (cdr (assoc :process
                            (nth-value
                             0
                             (%screen-layout-placements
                              columns rows state
                              mode
                              snapshot config))
                            :test #'eq)))))
    (when (and placement
               (or (not (eq mode :default))
                   (%screen-widget-fits-p placement)))
      (multiple-value-bind (body search-rectangle)
          (if search-p
              (%screen-process-search-layout placement config)
              placement)
        (append
         (when sort-p
           (%screen-draw-process-sort-panel target state config snapshot body))
         (when search-p
           (%screen-draw-process-search-panel
            target state config search-rectangle)))))))

(defun %screen-draw-active-process-modal
    (target state config snapshot columns rows)
  (let ((dialog-state
          (gethash :process-kill (ntop.app.domain:app-state-widget-v-states state))))
    (append
     (%screen-draw-process-panels target state config snapshot columns rows)
     (when (and dialog-state
                (eq (ntop.app.domain:app-state-active-dialog state)
                    :process-kill))
       (ntop.ui:draw-widget
        :process-termination-dialog
        target
        (ntop.ui:make-rectangle :x 0 :y 0 :width columns :height rows)
        dialog-state
        config
        (and snapshot
             (ntop.app.domain:collection-snapshot-process-sample snapshot)))))))
