(in-package #:ntop.app.application)

(declaim (ftype function %process-sort-state %store-process-sort-state))

(defparameter *disk-sort-key-columns*
  '(:disk :mount :used :free :total :used-percent :read-rate :write-rate))

(defun %table-sort-key (table)
  (ecase table
    (:disk :disk-sort)
    (:temperature :temperature-sort)))

(defun table-sort (states table)
  (let ((stored (gethash (%table-sort-key table) states)))
    (if stored
        (values (car stored) (cdr stored))
        (values (ecase table (:disk :disk) (:temperature :sensor))
                :ascending))))

(defun %next-table-sort-order (column current-column current-order)
  (cond
    ((not (eq column current-column))
     (if (member column '(:disk :mount :sensor) :test #'eq)
         :ascending
         :descending))
    ((eq current-order :ascending) :descending)
    (t :ascending)))

(defun %sort-table-by-column (state config table column)
  (if (eq table :process)
      (%store-process-sort-state
       state
       (ntop.process.domain:process-display-select-sort-key
        (shown-process-display state config)
        (%process-sort-state state config)
        column))
      (let ((states (ntop.app.domain:app-state-widget-v-states state)))
        (multiple-value-bind (current-column current-order)
            (table-sort states table)
          (setf (gethash (%table-sort-key table) states)
                (cons column
                      (%next-table-sort-order
                       column current-column current-order)))))))

(defun %table-sort-action-column (table action)
  (let ((kind (ntop.app.domain:app-action-kind action))
        (value (ntop.app.domain:app-action-value action)))
    (case table
      (:disk
       (when (and (eq kind :select)
                  (consp value)
                  (eq (first value) :disk-column))
         (nth (second value) *disk-sort-key-columns*)))
      (:temperature
       (when (eq kind :sort-processes)
         (case value
           (:temperature-name :sensor)
           (:temperature-value :temperature)))))))

(defun %table-sort-key-action (state config action)
  (when (null (ntop.app.domain:app-state-active-dialog state))
    (let* ((table (focused-table state config))
           (column (%table-sort-action-column table action)))
      (when column
        (%sort-table-by-column state config table column)
        t))))
