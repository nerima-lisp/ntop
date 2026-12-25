(in-package #:ntop.app.presentation)
(declaim (ftype function ntop.app.application:reconcile-process-row-selection
                ntop.app.application:process-row-selection-key))

(defvar *screen-background-only-p* nil)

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

(defun screen-process-sort-state (config &optional state)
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
(defun screen-process-search-layout (rectangle config)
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

(defun screen-process-widget-config (snapshot state config selected-p sort-state)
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
  "Return the shown rows, the row of each process that they stand for, the table
configuration, and the reconciled table state."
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
        (screen-process-widget-config
         snapshot state config
         (eq (ntop.app.domain:app-state-selected-widget state) :process)
         sort-state)
      (declare (ignore table-state))
      (values displayed-rows matching-rows table-config
              (ntop.app.application:reconcile-process-row-selection
               state displayed-rows table-config)))))

(defstruct (drawn-process-rows (:conc-name %drawn-process-))
  "The process rows on the screen. SELECTED-INDEX is NIL while the selected row is one
that the user has not seen yet."
  inputs rows matching-rows table-config sample selected-index)

(defun screen-drawn-process-rows (state)
  (gethash :process-shown-rows (ntop.app.domain:app-state-widget-v-states state)))

(defun select-drawn-process-row (state index)
  "Make INDEX of the drawn rows the row that a kill acts on, or no row when it is NIL."
  (let ((drawn (screen-drawn-process-rows state)))
    (when drawn
      (let ((copy (copy-drawn-process-rows drawn)))
        (setf (%drawn-process-selected-index copy) index
              (gethash :process-shown-rows
                       (ntop.app.domain:app-state-widget-v-states state))
              copy)))))

(defun drawn-process-selection-key (state)
  "Return the key of the row that a kill acts on, or NIL when no drawn row is selected."
  (let* ((drawn (screen-drawn-process-rows state))
         (index (and drawn (%drawn-process-selected-index drawn))))
    (and index
         (ntop.app.application:process-row-selection-key
          (nth index (%drawn-process-rows drawn))
          (%drawn-process-table-config drawn)))))

(defun follow-process-row-movement (state rows)
  "Keep the kill target on the selection that has moved over ROWS."
  (let ((drawn (screen-drawn-process-rows state)))
    (when drawn
      (select-drawn-process-row
       state
       (and (eq rows (%drawn-process-rows drawn))
            (%drawn-process-selected-index drawn)
            (ntop.ui:table-state-selected-index
             (gethash :process (ntop.app.domain:app-state-widget-v-states state))))))))

(defun %screen-draw-process-rows (snapshot state config sort-state process-series
                                  &optional current-time-unix-seconds)
  "Return the rows to draw and keep them for the movements and kills that follow. While
a dialog covers the table, return no rows and leave the selection as the user last saw it."
  (unless *screen-background-only-p*
    (multiple-value-bind (rows matching-rows table-config table-state)
        (%screen-process-rows snapshot state config sort-state process-series
                              current-time-unix-seconds)
      (setf (gethash :process-shown-rows
                     (ntop.app.domain:app-state-widget-v-states state))
            (make-drawn-process-rows
             :inputs (%screen-process-rows-inputs
                      snapshot state config sort-state
                      (getf process-series :previous-sample))
             :rows rows
             :matching-rows matching-rows
             :table-config table-config
             :sample (and snapshot
                          (ntop.app.domain:collection-snapshot-process-sample
                           snapshot))
             :selected-index (ntop.ui:table-state-selected-index table-state)))
      rows)))

(defun screen-process-rows-to-move-in
    (snapshot state config sort-state process-series)
  "Return the rows on the screen, or build them anew when an input changed. The clock
is not an input, so a movement walks the rows the user sees."
  (let ((drawn (screen-drawn-process-rows state)))
    (if (and drawn
             (%screen-same-process-rows-inputs-p
              (%drawn-process-inputs drawn)
              (%screen-process-rows-inputs
               snapshot state config sort-state
               (getf process-series :previous-sample))))
        (%drawn-process-rows drawn)
        (values
         (%screen-process-rows snapshot state config sort-state process-series)))))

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
(defun %screen-basic-sort-border-areas (menu-rectangle menu-areas config)
  "Return the area of the border below the basic sort list, where btm selects a choice."
  (let ((choices
          (mapcar #'car
                  (ntop.process.presentation:process-table-sort-options config)))
        (first-shown
          (find :sort-choice menu-areas :key #'ntop.ui:clickable-area-action))
        (height (ntop.ui:rectangle-height menu-rectangle)))
    (when first-shown
      (let ((start (position (ntop.ui:clickable-area-value first-shown) choices
                             :test #'eq)))
        (list
         (ntop.ui:make-clickable-area
          :rectangle
          (ntop.ui:make-rectangle
           :x (ntop.ui:rectangle-x menu-rectangle)
           :y (+ (ntop.ui:rectangle-y menu-rectangle) height)
           :width (ntop.ui:rectangle-width menu-rectangle)
           :height 1)
          :action :sort-choice-below
          :value (nth (min (+ start height) (1- (length choices))) choices)))))))

(defun %screen-draw-process-sort-panel (target state config snapshot rectangle)
  (multiple-value-bind (table-rectangle menu-rectangle table-pane menu-pane)
      (%screen-process-sort-layout rectangle config)
    (declare (ignore table-rectangle table-pane))
    (multiple-value-bind (table-state process-config)
        (screen-process-widget-config
         snapshot state config
         (or (ntop.shared.application:application-config-expanded-p config)
             (eq (ntop.app.application:focused-process-panel state)
                 :process-sort))
         (screen-process-sort-state config state))
      (declare (ignore table-state))
      (let* ((stored-state
               (gethash :process-sort
                        (ntop.app.domain:app-state-widget-v-states state)))
             (menu-areas
               (ntop.ui:draw-widget
                :process-sort-menu target menu-rectangle
                (if (typep stored-state 'ntop.ui:table-state)
                    stored-state
                    (ntop.process.presentation:make-process-sort-menu-state
                     process-config))
                process-config nil)))
        (cons
         (ntop.ui:make-clickable-area
          :rectangle menu-pane :action :process-panel :value :process-sort)
         (if (ntop.shared.application:application-config-basic-p config)
             (append menu-areas
                     (%screen-basic-sort-border-areas
                      menu-rectangle menu-areas process-config))
             menu-areas))))))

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
           (ntop.app.application:process-panel-open-p state :process-search))
         (sort-p
           (ntop.app.application:process-panel-open-p state :process-sort))
         (mode (screen-layout-mode state config))
         (placement
           (and (or search-p sort-p)
                (cdr (assoc :process
                            (nth-value
                             0
                             (screen-layout-placements
                              columns rows state
                              mode
                              snapshot config))
                            :test #'eq)))))
    (when (and placement
               (or (not (eq mode :default))
                   (%screen-widget-fits-p placement)))
      (multiple-value-bind (body search-rectangle)
          (if search-p
              (screen-process-search-layout placement config)
              placement)
        (append
         (when sort-p
           (%screen-draw-process-sort-panel target state config snapshot body))
         (when search-p
           (%screen-draw-process-search-panel
            target state config search-rectangle)))))))

(defun %screen-shown-kill-dialog (state)
  "Return the kill dialog that covers the whole screen, or NIL."
  (and (eq (ntop.app.domain:app-state-active-dialog state) :process-kill)
       (gethash :process-kill (ntop.app.domain:app-state-widget-v-states state))))

(defun %screen-draw-active-process-modal
    (target state config snapshot columns rows)
  (let ((dialog-state (%screen-shown-kill-dialog state)))
    (append
     (%screen-draw-process-panels target state config snapshot columns rows)
     (when dialog-state
       (ntop.ui:draw-widget
        :process-termination-dialog
        target
        (ntop.ui:make-rectangle :x 0 :y 0 :width columns :height rows)
        dialog-state
        config
        (and snapshot
             (ntop.app.domain:collection-snapshot-process-sample snapshot)))))))
