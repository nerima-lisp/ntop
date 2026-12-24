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

(defparameter *process-panels*
  '((:process-search . :process-search-background-p)
    (:process-sort . :process-sort-background-p)))

(defun focused-process-panel (state)
  (car (assoc (ntop.app.domain:app-state-active-dialog state)
              *process-panels* :test #'eq)))

(defun process-panel-open-p (state panel)
  (or (eq (focused-process-panel state) panel)
      (and (gethash (cdr (assoc panel *process-panels* :test #'eq))
                    (ntop.app.domain:app-state-widget-v-states state))
           t)))

(defun focus-process-panel (state panel)
  (let ((states (ntop.app.domain:app-state-widget-v-states state))
        (focused (focused-process-panel state)))
    (flet ((background-flag (name)
             (cdr (assoc name *process-panels* :test #'eq))))
      (when (and focused (not (eq focused panel)))
        (setf (gethash (background-flag focused) states) t))
      (when panel
        (remhash (background-flag panel) states)))
    (unless (eq focused panel)
      (if (and (eq focused :process-sort) (eq panel :process-search))
          (setf (gethash :process-search-from-sort-p states) t)
          (remhash :process-search-from-sort-p states)))
    (setf (ntop.app.domain:app-state-active-dialog state) panel)
    state))

(defun close-process-panels (state)
  (let ((states (ntop.app.domain:app-state-widget-v-states state)))
    (loop for (nil . flag) in *process-panels*
          do (remhash flag states))
    (when (focused-process-panel state)
      (setf (ntop.app.domain:app-state-active-dialog state) nil))
    state))
