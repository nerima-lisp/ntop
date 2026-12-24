(in-package #:ntop.app.application)

(defun %table-navigation-delta (value viewport-height)
  (case value
    ((:previous-row :scroll-up) -1)
    ((:next-row :scroll-down) 1)
    (:first-row :first)
    (:last-row :last)
    (:page-up (- viewport-height))
    (:page-down viewport-height)
    (:half-page-up (- (max 1 (floor viewport-height 2))))
    (:half-page-down (max 1 (floor viewport-height 2)))))

(defun %move-table-state (table-state movement row-count viewport-height)
  (ntop.ui:move-table-selection
   table-state
   (case movement
     (:first (- (ntop.ui:table-state-selected-index table-state)))
     (:last row-count)
     (otherwise movement))
   row-count
   viewport-height)
  table-state)

(defun %table-content-height (composition state config table)
  (let* ((rows (or (application-composition-screen-rows composition) 24))
         (content-rows (if (ntop.app.domain:app-state-paused-p state)
                           (max 0 (1- rows))
                           rows))
         (columns (or (application-composition-screen-columns composition) 80))
         (mode (ntop.app.presentation::%screen-layout-mode state config)))
    (if (eq table :cpu-legend)
        (ntop.app.presentation::%screen-cpu-list-height
         columns content-rows state mode config)
        (let ((placement
                (cdr (assoc (ecase table
                              (:process :process)
                              (:disk :disks)
                              (:temperature :temperature))
                            (ntop.app.presentation::%screen-layout-placements
                             columns content-rows state mode
                             (%composition-current-snapshot composition)
                             config)
                            :test #'eq))))
          (when placement
            (- (ntop.ui:rectangle-height
                (if (and (eq table :process)
                         (process-panel-open-p state :process-search))
                    (nth-value
                     0
                     (ntop.app.presentation::%screen-process-search-layout
                      placement
                      (ntop.app.presentation::%screen-config config mode)))
                    placement))
               (if (eq mode :basic) 0 2)))))))

(defun %table-viewport-height (composition state config table)
  (let ((content-height
          (or (%table-content-height composition state config table) 0)))
    (max 1 (if (> content-height 1) (1- content-height) content-height))))

(defun %table-row-count (composition config table)
  (let ((snapshot (%composition-current-snapshot composition)))
    (ecase table
      (:disk
       (length (ntop.app.presentation::%screen-disk-rows
                (composition-view-disk-rows (%composition-view composition))
                snapshot)))
      (:temperature
       (let ((sample
               (and snapshot
                    (ntop.app.domain:collection-snapshot-temperature-sample
                     snapshot))))
         (if sample
             (length (ntop.temperature.domain:temperature-sample-sensors sample))
             0)))
      (:cpu-legend
       (length (ntop.cpu.presentation::%cpu-legend-rows
                (and snapshot
                     (ntop.app.domain:collection-snapshot-cpu-sample snapshot))
                config
                5))))))

(defun %table-row-navigation-action (composition state action)
  (let* ((config (application-composition-config composition))
         (table (focused-table state config)))
    (when (and (member table '(:disk :temperature :cpu-legend) :test #'eq)
               (eq (ntop.app.domain:app-action-kind action) :navigation)
               (null (ntop.app.domain:app-state-active-dialog state)))
      (let* ((viewport-height
               (%table-viewport-height composition state config table))
             (movement (%table-navigation-delta
                        (ntop.app.domain:app-action-value action)
                        viewport-height)))
        (when movement
          (let* ((row-count (%table-row-count composition config table))
                 (states (ntop.app.domain:app-state-widget-v-states state))
                 (stored (gethash (table-state-key table) states))
                 (current (if (typep stored 'ntop.ui:table-state)
                              (ntop.ui:table-state-selected-index stored)
                              0))
                 (table-state
                   (%select-table-row
                    state table (min current (max 0 (1- row-count))))))
            (%move-table-state table-state movement row-count viewport-height)
            t))))))

(defun %battery-count (composition)
  (let* ((snapshot (%composition-current-snapshot composition))
         (sample
           (and snapshot
                (ntop.app.domain:collection-snapshot-battery-sample snapshot))))
    (if sample
        (length (ntop.battery.domain:battery-sample-devices sample))
        0)))

(defun %battery-tab-action (composition state action)
  "Show the battery beside the shown one. Return true when ACTION asks for it."
  (let ((offset
          (and (eq (ntop.app.domain:app-action-kind action) :select)
               (cdr (assoc (ntop.app.domain:app-action-value action)
                           '(((:battery-tab :left) . -1)
                             ((:battery-tab :right) . 1))
                           :test #'equal)))))
    (when offset
      (let ((last-index (1- (%battery-count composition)))
            (stored (gethash :battery
                             (ntop.app.domain:app-state-widget-v-states state))))
        (when (and (plusp last-index)
                   (null (ntop.app.domain:app-state-active-dialog state))
                   (battery-focused-p
                    state (application-composition-config composition)))
          (let ((current (if (typep stored 'ntop.ui:table-state)
                             (ntop.ui:table-state-selected-index stored)
                             0)))
            (%select-table-row
             state :battery
             (max 0 (min last-index (+ (min current last-index) offset)))))))
      t)))
