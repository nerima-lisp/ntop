(in-package #:ntop.app.application)

(declaim (ftype function ntop.app.presentation::%screen-basic-table-selection))

(defun widget-table (widget states)
  (let ((view (gethash widget states)))
    (case widget
      (:process :process)
      (:cpu-legend :cpu-legend)
      (:disks (unless (eq view :disk-io-graph) :disk))
      (:temperature
       (unless (member view '(:temperature-graph :battery) :test #'eq)
         :temperature)))))

(defun focused-table (state config)
  (let* ((states (ntop.app.domain:app-state-widget-v-states state))
         (selected (ntop.app.domain:app-state-selected-widget state))
         (basic-p
           (or (ntop.app.domain:app-state-basic-mode-p state)
               (ntop.shared.application:application-config-basic-p config))))
    (widget-table
     (cond
       (basic-p (ntop.app.presentation::%screen-basic-table-selection state))
       ((and (eq selected :cpu)
             (eq (gethash :screen-selection-id states) :cpu-legend))
        :cpu-legend)
       (t selected))
     states)))

(defun table-state-key (table)
  (ecase table
    (:process :process)
    (:cpu-legend :cpu)
    (:disk :disk-table)
    (:temperature :temperature-table)))
