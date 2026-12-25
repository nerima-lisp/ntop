(in-package #:ntop.app.application)
(defparameter *process-search-action-rules*
  '((:toggle-case . :toggle-case-sensitive)
    (:toggle-whole-word . :toggle-whole-word)
    (:toggle-regex . :toggle-regex)
    (:cursor-start . :move-home)
    (:cursor-end . :move-end)
    (:clear . :clear)
    (:delete-word-backward . :delete-previous-word)
    (:delete-backward . :backspace)
    (:delete-forward . :delete-forward)))
(defparameter *process-dialog-navigation-rules*
  '((:up . -1)
    (:down . 1)
    (:previous-row . -1)
    (:next-row . 1)
    (:scroll-up . -1)
    (:scroll-down . 1)
    (:page-up . (:page -1))
    (:page-down . (:page 1))
    (:half-page-up . (:half-page -1))
    (:half-page-down . (:half-page 1))))
(defparameter *process-sort-action-rules*
  '((:cpu . :cpu-percent)
    (:memory . :memory)
    (:gpu-utilization . :gpu-usage-percent)
    (:gpu-memory . :gpu-memory)))

(defun %process-dialog-area-at (composition action x y)
  (find-if
   (lambda (area)
     (let ((rectangle (ntop.ui:clickable-area-rectangle area)))
       (and (eq (ntop.ui:clickable-area-action area) action)
            (<= (ntop.ui:rectangle-x rectangle) x)
            (< x (+ (ntop.ui:rectangle-x rectangle)
                    (ntop.ui:rectangle-width rectangle)))
            (<= (ntop.ui:rectangle-y rectangle) y)
            (< y (+ (ntop.ui:rectangle-y rectangle)
                    (ntop.ui:rectangle-height rectangle))))))
   (reverse (application-composition-clickable-areas composition))))
(defun %copy-composition-table-state (state)
  (if (typep state 'ntop.ui:table-state)
      (copy-structure state)
      (ntop.ui:make-table-state)))
(defun %process-sort-state (state config)
  (ntop.app.presentation:screen-process-sort-state config state))
(defun %process-dialog-table-config (config snapshot sort-state &optional state)
  (let* ((gpu-sample
           (and snapshot
                (ntop.app.domain:collection-snapshot-gpu-sample snapshot)))
         (gpu-devices
           (and gpu-sample (ntop.gpu.domain:gpu-sample-devices gpu-sample)))
         (display (shown-process-display state config)))
    (ntop.process.presentation:make-process-table-config
     :sort-state sort-state
     :grouped-p (ntop.process.domain:process-display-grouped-p display)
     :grouped-by-tab-p
     (ntop.process.domain:process-display-grouped-by-tab-p display)
     :show-command-p (ntop.process.domain:process-display-command-p display)
     :memory-mode (ntop.process.domain:process-display-memory-mode display)
     :gpu-available-p
     (and gpu-devices
          (not
           (ntop.shared.application:application-config-disable-gpu-p config)))
     :focused-p t
     :show-current-entry-when-unfocused-p t
     :show-scroll-position-p
     (ntop.shared.application:application-config-show-table-scroll-position-p
      config)
     :column-ids
     (ntop.shared.application:application-config-process-columns config))))

(defun %ensure-process-search-field (state config)
  (let* ((states (ntop.app.domain:app-state-widget-v-states state))
         (stored (gethash :process-search states)))
    (unless
        (typep stored
               'ntop.process.presentation:process-search-field-state)
      (setf stored
            (ntop.process.presentation:set-process-search-command
             (ntop.process.presentation:make-process-search-field-state
              :config config)
             (ntop.process.domain:process-display-command-p
              (shown-process-display state config)))
            (gethash :process-search states) stored))
    stored))
(defun %copy-process-search-field (field)
  (let* ((copy (copy-structure field))
         (application-state
           (copy-structure
            (ntop.process.presentation:process-search-field-state-application-state
             field))))
    (setf
     (ntop.process.presentation:process-search-field-state-application-state
      copy)
     application-state)
    copy))

(defun %reset-open-dialogs (state)
  "Close help and the kill dialog and clear the search text, as btm does on reset."
  (let* ((states (ntop.app.domain:app-state-widget-v-states state))
         (field (gethash :process-search states)))
    (when field
      (let ((copy (%copy-process-search-field field)))
        (ntop.process.presentation:transition-process-search-field copy :clear)
        (setf (gethash :process-search states) copy)))
    (case (ntop.app.domain:app-state-active-dialog state)
      ((:help :help-search) (close-help-dialog state))
      (:process-kill
       (remhash :process-kill states)
       (setf (ntop.app.domain:app-state-active-dialog state) nil)))
    state))

(defun %blur-process-search-field (state field)
  (let ((copy (%copy-process-search-field field)))
    (ntop.process.presentation:transition-process-search-field copy :blur)
    (setf (gethash :process-search
                   (ntop.app.domain:app-state-widget-v-states state))
          copy)
    copy))
(defun %focus-process-search-field (state config)
  (let ((field (%ensure-process-search-field state config)))
    (unless (ntop.process.presentation:process-search-field-state-focused-p field)
      (setf field (%copy-process-search-field field)
            (gethash :process-search
                     (ntop.app.domain:app-state-widget-v-states state))
            field)
      (ntop.process.presentation:transition-process-search-field field :focus))
    field))

(defun %process-search-transition-action (state action config)
  (flet ((close-search ()
           (remhash :process-search-background-p
                    (ntop.app.domain:app-state-widget-v-states state))
           (setf (ntop.app.domain:app-state-active-dialog state) nil)))
    (let* ((kind (ntop.app.domain:app-action-kind action))
           (value (ntop.app.domain:app-action-value action))
           (field (%ensure-process-search-field state config)))
      (cond
        ((and (eq kind :search) (eq value :submit))
         (%blur-process-search-field state field)
         (close-search)
         t)
        ((and (eq kind :search)
              (or (stringp value)
                  (assoc value *process-search-action-rules* :test #'eq)))
         (let* ((copy (%copy-process-search-field field))
                (rule (assoc value *process-search-action-rules* :test #'eq)))
           (ntop.process.presentation:transition-process-search-field
            copy
            (if (stringp value) :insert-text (cdr rule))
            (and (stringp value) value))
           (setf (gethash :process-search
                          (ntop.app.domain:app-state-widget-v-states state))
                 copy)
           t))
        ((and (eq kind :navigation)
              (member value '(:left :right) :test #'eq))
         (let ((copy (%copy-process-search-field field)))
           (ntop.process.presentation:transition-process-search-field
            copy
            (if (eq value :left) :move-left :move-right))
           (setf (gethash :process-search
                          (ntop.app.domain:app-state-widget-v-states state))
                 copy)
           t))
        ((and (eq kind :dialog)
              (consp value)
              (eq (first value) :close)
              (eq (second value) :process-search))
         (%blur-process-search-field state field)
         (close-search)
         t)
        (t nil)))))

(defun %process-dialog-navigation-delta (value viewport-height)
  (let ((rule (assoc value *process-dialog-navigation-rules* :test #'eq)))
    (when rule
      (let ((movement (cdr rule)))
        (if (listp movement)
            (* (second movement)
               (max 1
                    (if (eq (first movement) :half-page)
                        (floor viewport-height 2)
                        viewport-height)))
            movement)))))

(defun %process-sort-dialog-state (state sort-config)
  (let* ((states (ntop.app.domain:app-state-widget-v-states state))
         (stored (gethash :process-sort states)))
    (if (typep stored 'ntop.ui:table-state)
        stored
        (setf (gethash :process-sort states)
              (ntop.process.presentation:make-process-sort-menu-state
               sort-config)))))

(defun %store-process-sort-state (state sort-state)
  (setf (gethash :process-sort-state
                 (ntop.app.domain:app-state-widget-v-states state))
        sort-state)
  sort-state)

(defun %process-sort-action-key (value sort-config)
  "Return the column VALUE asks for, or NIL when the table does not show it."
  (let ((key
          (or
           (cdr (assoc value *process-sort-action-rules* :test #'eq))
           (case value
             (:pid-or-count
              (if (ntop.process.presentation:process-table-config-grouped-p
                   sort-config)
                  :count
                  :pid))
             (:name
              (if (ntop.process.presentation:process-table-config-show-command-p
                   sort-config)
                  :command
                  :name))
             (otherwise value)))))
    (car (assoc key (ntop.process.presentation:process-table-sort-options
                     sort-config)
                :test #'eq))))

(defun %apply-process-sort-choice (state config snapshot index)
  (let* ((sort-state (%process-sort-state state config))
         (sort-config
           (%process-dialog-table-config config snapshot sort-state state))
         (choices
           (ntop.process.presentation:process-table-sort-options sort-config))
         (menu-state
           (%copy-composition-table-state
            (%process-sort-dialog-state state sort-config))))
    (when (and (integerp index) (<= 0 index) (< index (length choices)))
      (ntop.process.presentation:select-process-sort-menu-choice
       menu-state index (length choices))
      (multiple-value-bind (next-sort-state result)
          (ntop.process.presentation:apply-process-sort-menu-choice
           sort-config menu-state (shown-process-display state config))
        (when (eq result :selected)
          (%store-process-sort-state state next-sort-state))
        (setf (gethash :process-sort
                       (ntop.app.domain:app-state-widget-v-states state))
              menu-state)
        (setf (ntop.app.domain:app-state-active-dialog state) nil)
        t))))

(defun %open-process-sort-dialog (state config snapshot)
  (let* ((sort-state (%process-sort-state state config))
         (sort-config
           (%process-dialog-table-config config snapshot sort-state state)))
    (setf (gethash :process-sort
                   (ntop.app.domain:app-state-widget-v-states state))
          (ntop.process.presentation:make-process-sort-menu-state sort-config))
    t))

(defun %process-kill-target (composition state config snapshot)
  "Return the identities of the processes in the selected row that still run, and its name.
Return nothing when a screen was drawn but never showed the process table."
  (when (and snapshot
             (or (ntop.app.presentation:screen-drawn-process-rows state)
                 (null (application-composition-screen composition))))
    (multiple-value-bind (pids name sample)
        (ntop.app.presentation:resolve-selected-process-targets
         state config snapshot
         (%composition-previous-process-sample composition))
      (values (ntop.process.domain:running-process-identities
               (ntop.process.domain:process-identities sample pids)
               (application-composition-latest-process-sample composition))
              name))))

(defun %open-process-kill-dialog (composition state config)
  (let* ((snapshot (%composition-current-snapshot composition))
         (sample
           (and snapshot
                (ntop.app.domain:collection-snapshot-process-sample snapshot))))
    (multiple-value-bind (identities process-name)
        (%process-kill-target composition state config snapshot)
      (multiple-value-bind (dialog result)
          (ntop.process.presentation:open-process-termination-dialog
           (mapcar #'car identities) process-name sample config identities)
        (if (eq result :opened)
            (setf (gethash :process-kill
                           (ntop.app.domain:app-state-widget-v-states state))
                  dialog)
            (progn
              (remhash :process-kill
                       (ntop.app.domain:app-state-widget-v-states state))
              (setf (ntop.app.domain:app-state-active-dialog state) nil)))
        t))))

(defun %move-process-kill-selection
    (composition state dialog amount viewport-height)
  (when dialog
    (let ((copy (ntop.process.presentation:copy-process-termination-dialog-state
                 dialog)))
      (ntop.process.presentation:move-process-termination-dialog-selection
       copy
       (application-composition-latest-process-sample composition)
       amount
       viewport-height)
      (setf (gethash :process-kill
                     (ntop.app.domain:app-state-widget-v-states state))
            copy))))

(defun %select-process-kill-choice (composition state dialog index)
  (when dialog
    (let* ((copy (ntop.process.presentation:copy-process-termination-dialog-state
                  dialog))
           (sample (application-composition-latest-process-sample composition))
           (selection-index
            (if (eq index most-positive-fixnum) 0 index)))
      (ntop.process.presentation:select-process-termination-dialog-choice
       copy sample selection-index)
      (setf (gethash :process-kill
                     (ntop.app.domain:app-state-widget-v-states state))
            copy))))

(defun %process-sort-dialog-action (composition state action config)
  (let* ((kind (ntop.app.domain:app-action-kind action))
         (value (ntop.app.domain:app-action-value action))
         (snapshot (%composition-current-snapshot composition))
         (sort-state (%process-sort-state state config))
         (sort-config
           (%process-dialog-table-config config snapshot sort-state state))
         (menu-state
           (%process-sort-dialog-state state sort-config))
         (choices
           (ntop.process.presentation:process-table-sort-options sort-config))
         (page-size (%table-viewport-height composition state config :process)))
    (flet ((select-choice (index)
             (when (and (integerp index) (<= 0 index) (< index (length choices)))
               (let ((copy (%copy-composition-table-state menu-state)))
                 (ntop.process.presentation:select-process-sort-menu-choice
                  copy index (length choices))
                 (setf (gethash :process-sort
                                (ntop.app.domain:app-state-widget-v-states state))
                       copy)
                 t))))
      (cond
        ((eq kind :sort-processes)
         (if (eq value :apply)
             (%apply-process-sort-choice
              state config snapshot
              (ntop.ui:table-state-selected-index menu-state))
             (multiple-value-bind (x y pointer-p)
                 (%selection-pointer-coordinates value :sort-choice)
               (if pointer-p
                   (let ((area (or (%process-dialog-area-at
                                    composition :sort-choice x y)
                                   (%process-dialog-area-at
                                    composition :sort-choice-below x y))))
                     (let ((index
                             (and area
                                  (position
                                   (ntop.ui:clickable-area-value area)
                                   choices :key #'car :test #'eq))))
                       (or (select-choice index) t)))
                   t))))
        ((eq kind :navigation)
         (cond
           ((eq value :first-row)
            (select-choice 0)
            t)
           ((eq value :last-row)
            (select-choice (max 0 (1- (length choices))))
            t)
           (t
            (let ((movement (%process-dialog-navigation-delta value page-size)))
              (when movement
                (let ((copy (%copy-composition-table-state menu-state)))
                  (ntop.process.presentation:move-process-sort-menu-selection
                   copy movement (length choices) page-size)
                  (setf (gethash :process-sort
                                 (ntop.app.domain:app-state-widget-v-states state))
                        copy))
                t)))))
        ((and (eq kind :dialog)
              (member value '(:choice-up :choice-down) :test #'eq))
         (let ((movement (if (eq value :choice-up) -1 1))
               (copy (%copy-composition-table-state menu-state)))
           (ntop.process.presentation:move-process-sort-menu-selection
            copy movement (length choices) page-size)
           (setf (gethash :process-sort
                          (ntop.app.domain:app-state-widget-v-states state))
                 copy)
           t))
        (t nil)))))

(defun %process-direct-sort-action (state action config snapshot)
  (let* ((value (ntop.app.domain:app-action-value action))
         (sort-state (%process-sort-state state config))
         (sort-config (%process-dialog-table-config config snapshot sort-state state))
         (key (%process-sort-action-key value sort-config)))
    (when key
      (%store-process-sort-state
       state
       (ntop.process.domain:process-display-select-sort-key
        (shown-process-display state config) sort-state key))
      t)))
