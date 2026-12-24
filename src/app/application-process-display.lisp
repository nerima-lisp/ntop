(in-package #:ntop.app.application)

(declaim (ftype function focused-table %process-sort-state %store-process-sort-state
                %copy-process-search-field
                ntop.app.presentation::%drawn-process-selection-key))

(defun shown-process-display (state config)
  "Return the process display the user chose, or the one CONFIG starts with."
  (or (and state
           (gethash :process-display (ntop.app.domain:app-state-widget-v-states state)))
      (ntop.process.domain:make-process-display
       :tree-p
       (ntop.shared.application:application-config-process-default-tree-p config)
       :tree-collapsed-p
       (ntop.shared.application:application-config-process-tree-collapse-p config)
       :grouped-p
       (ntop.shared.application:application-config-process-default-grouped-p config)
       :command-p
       (ntop.shared.application:application-config-process-show-command-p config)
       :bytes-p
       (ntop.shared.application:application-config-process-default-memory-value-p
        config)
       :hide-kernel-threads-p
       (and (member :linux *features*)
            (ntop.shared.application:application-config-process-hide-kernel-threads-p
             config)))))

(defun %store-process-display (state config display)
  (let* ((states (ntop.app.domain:app-state-widget-v-states state))
         (sort-state (%process-sort-state state config))
         (sort-key (ntop.process.domain:process-display-sort-key
                    display (ntop.process.domain:process-sort-state-key sort-state))))
    (setf (gethash :process-display states) display)
    (unless sort-key
      (remhash :process-sort-state states)
      (setf sort-state (%process-sort-state state config)
            sort-key (ntop.process.domain:process-sort-state-key sort-state)))
    (%store-process-sort-state
     state
     (ntop.process.domain:make-process-sort-state
      :key sort-key
      :order (ntop.process.domain:process-sort-state-order sort-state)
      :memory-mode (ntop.process.domain:process-display-memory-mode display)))))

(defun %change-process-branch (state config change)
  (let ((key (or (gethash :process-selected-key
                          (ntop.app.domain:app-state-widget-v-states state))
                 (ntop.app.presentation::%drawn-process-selection-key state))))
    (setf (gethash :process-display (ntop.app.domain:app-state-widget-v-states state))
          (ntop.process.domain:process-display-change-branch
           (shown-process-display state config)
           (and (eq (first key) :pid) (second key))
           change))))

(defun %toggle-process-command (state config)
  (let* ((display (ntop.process.domain:process-display-toggle-command
                   (shown-process-display state config)))
         (command-p (ntop.process.domain:process-display-command-p display))
         (states (ntop.app.domain:app-state-widget-v-states state))
         (field (gethash :process-search states)))
    (%store-process-display state config display)
    (when field
      (setf (gethash :process-search states)
            (ntop.process.presentation:set-process-search-command
             (%copy-process-search-field field) command-p)))))

(defun %process-display-action (composition state action)
  "Apply ACTION to the process display. Return true when ACTION is about it."
  (let ((config (application-composition-config composition))
        (value (ntop.app.domain:app-action-value action)))
    (when (and (null (ntop.app.domain:app-state-active-dialog state))
               (eq (focused-table state config) :process))
      (flet ((store (display)
               (%store-process-display state config display)
               t))
        (case (ntop.app.domain:app-action-kind action)
          (:select
           (when (eq value :toggle-process-tab)
             (store (ntop.process.domain:process-display-toggle-grouping
                     (shown-process-display state config)))))
          (:toggle-process-tree
           (store
            (ntop.process.domain:process-display-toggle-tree
             (shown-process-display state config)
             (ntop.shared.application:application-config-process-tree-collapse-p
              config))))
          (:toggle-process-tree-branch
           (%change-process-branch state config (or value :toggle))
           t)
          (:set-process-display-mode
           (case value
             (:command
              (%toggle-process-command state config)
              t)
             (:memory-values
              (store (ntop.process.domain:process-display-toggle-memory
                      (shown-process-display state config))))
             (:kernel-threads
              (when (member :linux *features*)
                (store (ntop.process.domain:process-display-toggle-kernel-threads
                        (shown-process-display state config))))))))))))

(defun %basic-memory-action (state config action)
  "Switch the basic memory gauges between amounts and percentages.
Return true when ACTION asks for it."
  (let ((states (ntop.app.domain:app-state-widget-v-states state)))
    (when (and (eq (ntop.app.domain:app-action-kind action)
                   :set-process-display-mode)
               (eq (ntop.app.domain:app-action-value action) :memory-values)
               (null (ntop.app.domain:app-state-active-dialog state))
               (basic-layout-p state config)
               (eq (ntop.app.presentation::%screen-basic-focus state) :memory))
      (setf (gethash :basic-memory-percent-p states)
            (not (gethash :basic-memory-percent-p states)))
      t)))

(defun %toggle-clicked-process-branch (state config table row)
  "Toggle the branch at ROW when it is the selected row of a process tree."
  (let ((table-state (gethash :process
                              (ntop.app.domain:app-state-widget-v-states state))))
    (when (and (eq table :process)
               (ntop.process.domain:process-display-tree
                (shown-process-display state config))
               (typep table-state 'ntop.ui:table-state)
               (eql row (ntop.ui:table-state-selected-index table-state)))
      (%change-process-branch state config :toggle))))
