(in-package #:ntop.app.application)
(defun %composition-previous-process-sample (composition)
  (if (application-composition-paused-p composition)
      (application-composition-frozen-previous-process-sample composition)
      (application-composition-previous-process-sample composition)))
(defun %process-row-for-selection (item)
  (if (ntop.process.domain:process-tree-entry-p item)
      (ntop.process.domain:process-tree-entry-row item)
      item))
(defun %process-row-selection-key (item table-config)
  (let ((row (%process-row-for-selection item)))
    (when row
      (if (ntop.process.presentation:process-table-config-grouped-p
           table-config)
          (let ((key-kind
                  (if
                   (ntop.process.presentation:process-table-config-show-command-p
                    table-config)
                   :command
                   :name)))
            (list :group
                  key-kind
                  (if (eq key-kind :command)
                      (ntop.process.domain:process-row-command row)
                      (ntop.process.domain:process-row-name row))))
          (list :pid (ntop.process.domain:process-row-pid row))))))
(defun %process-row-key-index (key rows table-config)
  (position key
            rows
            :key (lambda (row)
                   (%process-row-selection-key row table-config))
            :test (function equal)))
(defun %clamp-process-row-index (index row-count)
  (if (zerop row-count)
      0
      (min (max 0 (if (integerp index) index 0)) (1- row-count))))
(defun %store-process-selection-key (state key)
  (let ((states (ntop.app.domain:app-state-widget-v-states state)))
    (if key
        (setf (gethash :process-selected-key states) key)
        (remhash :process-selected-key states))))
(defun %reconcile-process-row-selection (state rows table-config)
  "Return the table state with the row to select in ROWS. A row that the user chose is
followed by its key; before that the selection stays on its line."
  (let* ((widget-states
           (ntop.app.domain:app-state-widget-v-states state))
         (stored-state (gethash :process widget-states))
         (table-state
           (if (typep stored-state (quote ntop.ui:table-state))
               (copy-structure stored-state)
               (ntop.ui:make-table-state)))
         (stored-key (gethash :process-selected-key widget-states))
         (matched-index
           (and stored-key
                (%process-row-key-index stored-key rows table-config)))
         (selected-index
           (if matched-index
               matched-index
               (%clamp-process-row-index
                (ntop.ui:table-state-selected-index table-state)
                (length rows)))))
    (setf (ntop.ui:table-state-selected-index table-state) selected-index
          (gethash :process widget-states) table-state)
    (when stored-key
      (%store-process-selection-key
       state
       (%process-row-selection-key (nth selected-index rows) table-config)))
    table-state))
(defun %apply-process-row-navigation
    (state action rows table-config viewport-height)
  (let* ((value (ntop.app.domain:app-action-value action))
         (viewport-height (max 1 viewport-height))
         (movement (%table-navigation-delta value viewport-height)))
    (when movement
      (%reconcile-process-row-selection state rows table-config)
      (let* ((widget-states
               (ntop.app.domain:app-state-widget-v-states state))
             (table-state
               (copy-structure (gethash :process widget-states)))
             (row-count (length rows)))
        (%move-table-state table-state movement row-count viewport-height)
        (setf (gethash :process widget-states) table-state)
        (%store-process-selection-key
         state
         (%process-row-selection-key
          (nth (ntop.ui:table-state-selected-index table-state) rows)
          table-config))
        t))))
(defun %process-row-navigation-action (composition state action)
  (let ((value (ntop.app.domain:app-action-value action)))
    (when
        (and (eq (ntop.app.domain:app-action-kind action) :navigation)
             (null (ntop.app.domain:app-state-active-dialog state))
             (eq (focused-table state (application-composition-config composition))
                 :process)
             (%table-navigation-delta value 1))
      (let* ((config (application-composition-config composition))
             (snapshot (%composition-current-snapshot composition))
             (sort-state
               (ntop.app.presentation::%screen-process-sort-state
                config state)))
        (let ((rows (ntop.app.presentation::%screen-process-rows-to-move-in
                     snapshot
                     state
                     config
                     sort-state
                     (list :previous-sample
                           (%composition-previous-process-sample composition)))))
          (multiple-value-bind (table-state table-config)
              (ntop.app.presentation::%screen-process-widget-config
               snapshot state config t sort-state)
            (declare (ignore table-state))
            (when (%apply-process-row-navigation
                   state
                   action
                   rows
                   table-config
                   (%table-viewport-height composition state config :process))
              (ntop.app.presentation::%follow-process-row-movement state rows)
              t)))))))

(defun %confirm-process-kill-dialog (composition dialog sample)
  (nth-value
   1
   (ntop.process.presentation:confirm-process-termination-dialog
    dialog sample
    (application-composition-config composition)
    (application-composition-process-signal-sender composition))))
