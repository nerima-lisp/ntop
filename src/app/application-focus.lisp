(in-package #:ntop.app.application)

(declaim (ftype function ntop.app.presentation::%screen-basic-focus))

(defun widget-table (widget states)
  (let ((view (gethash widget states)))
    (case widget
      (:process :process)
      (:cpu-legend :cpu-legend)
      (:disks (unless (eq view :disk-io-graph) :disk))
      (:temperature
       (unless (member view '(:temperature-graph :battery) :test #'eq)
         :temperature)))))

(defun basic-layout-p (state config)
  (or (ntop.app.domain:app-state-basic-mode-p state)
      (ntop.shared.application:application-config-basic-p config)))

(defun battery-focused-p (state config)
  "Return true when the battery view takes the keys."
  (if (basic-layout-p state config)
      (eq (ntop.app.presentation::%screen-basic-focus state) :battery)
      (and (eq (ntop.app.domain:app-state-selected-widget state) :temperature)
           (eq (gethash :temperature
                        (ntop.app.domain:app-state-widget-v-states state))
               :battery))))

(defun focused-table (state config)
  (let ((states (ntop.app.domain:app-state-widget-v-states state))
        (selected (ntop.app.domain:app-state-selected-widget state)))
    (widget-table
     (cond
       ((basic-layout-p state config)
        (ntop.app.presentation::%screen-basic-focus state))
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
    (:temperature :temperature-table)
    (:battery :battery)))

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
    (setf (ntop.app.domain:app-state-active-dialog state) panel)
    state))

(defun open-help-dialog (state)
  "Show help over STATE. Closing it gives the keys back to an open sort list."
  (when (eq (ntop.app.domain:app-state-active-dialog state) :process-sort)
    (setf (gethash :help-over-process-sort-p
                   (ntop.app.domain:app-state-widget-v-states state))
          t))
  (setf (ntop.app.domain:app-state-active-dialog state) :help)
  state)

(defun close-help-dialog (state)
  (let* ((states (ntop.app.domain:app-state-widget-v-states state))
         (over-sort-p (gethash :help-over-process-sort-p states)))
    (remhash :help-over-process-sort-p states)
    (setf (ntop.app.domain:app-state-active-dialog state)
          (and over-sort-p :process-sort))
    state))

(defun close-process-panels (state)
  (let ((states (ntop.app.domain:app-state-widget-v-states state)))
    (loop for (nil . flag) in *process-panels*
          do (remhash flag states))
    state))
