(in-package #:ntop.app.application)

(declaim (ftype function %blur-process-search-field %store-process-selection-key
                ntop.app.presentation:select-drawn-process-row
                ntop.app.presentation:drawn-process-selection-key))

(defparameter *widget-view-cycles*
  '((:memory nil :gpu)
    (:temperature nil :temperature-graph :battery)
    (:disks nil :disk-io-graph)))

(defun next-widget-view (widget current-view)
  (let ((cycle (assoc widget *widget-view-cycles* :test (function eq))))
    (when cycle
      (let ((position (position current-view (cdr cycle) :test (function eq))))
        (when position
          (nth (mod (1+ position) (length (cdr cycle))) (cdr cycle)))))))

(defun %copy-widget-view-states (states)
  (let ((copy (make-hash-table :test (hash-table-test states)
                              :size (max 1 (hash-table-count states)))))
    (maphash (lambda (widget view)
               (setf (gethash widget copy) view))
             states)
    copy))

(defun %copy-application-state (state)
  (let ((copy (ntop.app.domain:copy-app-state state)))
    (setf (ntop.app.domain:app-state-widget-v-states copy)
          (%copy-widget-view-states
           (ntop.app.domain:app-state-widget-v-states state)))
    copy))

(defun %forward-transition (state action)
  (values state action nil))

(defun %selectable-widget-p (widget)
  (member widget '(:cpu :memory :gpu :network :disks :temperature :battery
                   :process :temperature-graph :disk-io-graph)
          :test (function eq)))

(defun %selected-widget-from-action (value)
  (cond
    ((%selectable-widget-p value) value)
    ((and (consp value)
          (eq (first value) :widget)
          (%selectable-widget-p (second value)))
     (second value))))
(defun %selection-pointer-coordinates (value marker)
  (when (listp value)
    (cond
      ((and (= (length value) 3)
            (eq (first value) marker)
            (integerp (second value))
            (integerp (third value)))
       (values (second value) (third value) t))
      ((and (= (length value) 4)
            (eq (first value) :pointer)
            (eq (second value) marker)
            (integerp (third value))
            (integerp (fourth value)))
       (values (third value) (fourth value) t)))))

(defun %composition-clickable-area-at (composition action x y)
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

(defun %screen-pointer-coordinates (value)
  (dolist (marker '(:widget :process-row :table-cell :cpu-series
                    :basic-mode-widget :sort-choice :battery-tab)
                  (values nil nil nil))
    (multiple-value-bind (x y pointer-p)
        (%selection-pointer-coordinates value marker)
      (when pointer-p
        (return (values x y marker))))))

(defun %select-table-row (state table index)
  (let* ((states (ntop.app.domain:app-state-widget-v-states state))
         (key (table-state-key table))
         (stored (gethash key states))
         (table-state (if (typep stored 'ntop.ui:table-state)
                          (copy-structure stored)
                          (ntop.ui:make-table-state))))
    (setf (ntop.ui:table-state-selected-index table-state) index
          (gethash key states) table-state)
    (when (eq table :process)
      (ntop.app.presentation:select-drawn-process-row state index)
      (%store-process-selection-key
       state (ntop.app.presentation:drawn-process-selection-key state)))
    table-state))

(defun %clicked-table-value (composition action x y)
  (let ((area (%composition-clickable-area-at composition action x y)))
    (and area (ntop.ui:clickable-area-value area))))

(defun %column-inside-frame (composition action x y)
  "Return X, or the column beside X when X is a side border of the ACTION area at X, Y."
  (let ((area (%composition-clickable-area-at composition action x y)))
    (if area
        (let* ((rectangle (ntop.ui:clickable-area-rectangle area))
               (left (ntop.ui:rectangle-x rectangle))
               (right (+ left (ntop.ui:rectangle-width rectangle) -1)))
          (max (1+ left) (min x (1- right))))
        x)))

(defun %clicked-table-row (composition action x y)
  "Return the row of the ACTION area on line Y at X, or beside X when X is a side border."
  (or (%clicked-table-value composition action x y)
      (%clicked-table-value
       composition action
       (%column-inside-frame composition :screen-widget x y) y)))

(defun %focus-clicked-widget (composition state clicked x y)
  (let* ((states (ntop.app.domain:app-state-widget-v-states state))
         (idle-p (null (ntop.app.domain:app-state-active-dialog state)))
         (drawn-row (and idle-p (%clicked-table-row composition :select-row x y)))
         (row (or drawn-row
                  (and idle-p
                       (%clicked-table-row composition :select-last-row x y))))
         (column
           (and idle-p (%clicked-table-value composition :sort-column x y)))
         (battery
           (and idle-p (%clicked-table-value composition :battery-tab x y)))
         (focus
           (cond
             ((and (eq clicked :cpu) (integerp row)) :cpu-legend)
             ((and (eq clicked :temperature)
                   (ntop.app.domain:app-state-basic-mode-p state))
              (ntop.app.presentation:screen-basic-table-selection state))
             (t clicked)))
         (table (widget-table focus states)))
    (setf (gethash :screen-selection-id states) focus)
    (when (and table (integerp row))
      (when drawn-row
        (%toggle-clicked-process-branch
         state (application-composition-config composition) table row))
      (%select-table-row state table row))
    (when battery
      (%select-table-row state :battery battery))
    (when (and table column)
      (%sort-table-by-column
       state (application-composition-config composition) table column))
    (ntop.app.domain:make-app-action
     :kind :select :value (if (eq focus :cpu-legend) :cpu focus))))

(defun %blur-process-panels (state)
  (let ((field (gethash :process-search
                        (ntop.app.domain:app-state-widget-v-states state))))
    (case (focused-process-panel state)
      (:process-search
       (when field
         (%blur-process-search-field state field))
       (focus-process-panel state nil))
      (:process-sort
       (focus-process-panel state nil)))))

(defun %step-basic-table (state config origin offset)
  "Show the table OFFSET places to the right of the table ORIGIN."
  (let* ((tables (ntop.app.presentation:screen-basic-tables config))
         (index (or (position origin tables :test #'eq) 0)))
    (setf (gethash :basic-table-selection
                   (ntop.app.domain:app-state-widget-v-states state))
          (nth (mod (+ index offset) (length tables)) tables))))

(defun %focus-clicked-process-panel (composition state panel x y)
  (setf (ntop.app.domain:app-state-selected-widget state) :process
        (gethash :screen-selection-id
                 (ntop.app.domain:app-state-widget-v-states state))
        :process
        (application-composition-selection-active-p composition) t)
  (unless (eq (focused-process-panel state) panel)
    (%blur-process-panels state)
    (focus-process-panel state panel))
  (if (eq panel :process-search)
      (ntop.app.domain:make-app-action :kind :search :value :process)
      (ntop.app.domain:make-app-action
       :kind :sort-processes
       :value (list :pointer :sort-choice
                    (%column-inside-frame composition :process-panel x y) y))))

(defun %screen-selection-pointer-action (composition state action)
  (unless (member (ntop.app.domain:app-action-kind action)
                  '(:select :basic :sort-processes))
    (return-from %screen-selection-pointer-action action))
  (let ((value (ntop.app.domain:app-action-value action))
        (states (ntop.app.domain:app-state-widget-v-states state)))
    (multiple-value-bind (x y marker) (%screen-pointer-coordinates value)
      (let ((panel
              (and marker
                   (or (null (ntop.app.domain:app-state-active-dialog state))
                       (focused-process-panel state))
                   (%clicked-table-value composition :process-panel x y)))
            (arrow
              (and marker
                   (or (null (ntop.app.domain:app-state-active-dialog state))
                       (focused-process-panel state))
                   (%clicked-table-value composition :basic-table-arrow x y)))
            (clicked
              (and marker
                   (%clicked-table-value composition :screen-widget x y)))
            (widget
              (and (not (eq (ntop.app.domain:app-action-kind action)
                            :sort-processes))
                   (%selected-widget-from-action value))))
        (cond
          (panel
           (%focus-clicked-process-panel composition state panel x y))
          (arrow
           (%blur-process-panels state)
           (%focus-clicked-widget
            composition state
            (%step-basic-table
             state (application-composition-config composition)
             (ntop.app.presentation:screen-basic-table-selection state) arrow)
            x y))
          (clicked
           (%blur-process-panels state)
           (%focus-clicked-widget composition state clicked x y))
          (t
           (when widget
             (setf (gethash :screen-selection-id states) widget))
           action))))))

(defun %transition-select (state action)
  (let ((widget
          (%selected-widget-from-action
           (ntop.app.domain:app-action-value action))))
    (if widget
        (progn
          (setf (ntop.app.domain:app-state-selected-widget state) widget)
          (values state nil nil))
        (values state action nil))))

(defun %transition-widget-view (state action)
  (unless (ntop.app.domain:app-state-basic-mode-p state)
    (let* ((widget (or (ntop.app.domain:app-action-value action)
                       (ntop.app.domain:app-state-selected-widget state)))
           (cycle (assoc widget *widget-view-cycles* :test (function eq))))
      (when cycle
        (let* ((states (ntop.app.domain:app-state-widget-v-states state))
               (next-view (next-widget-view widget (gethash widget states))))
          (if next-view
              (setf (gethash widget states) next-view)
              (remhash widget states))))))
  (values state nil nil))

(defun %set-or-toggle (current value)
  (cond
    ((null value) (not current))
    ((eq value t) t)
    ((eq value :toggle) (not current))
    (t current)))

(defun %transition-expand (state action)
  (unless (ntop.app.domain:app-state-basic-mode-p state)
    (setf (ntop.app.domain:app-state-expanded-p state)
          (%set-or-toggle (ntop.app.domain:app-state-expanded-p state)
                          (ntop.app.domain:app-action-value action))))
  (values state nil nil))

(defun %transition-basic-mode (state action)
  (let ((value (ntop.app.domain:app-action-value action)))
    (if (or (null value) (eq value t) (eq value :toggle))
        (setf (ntop.app.domain:app-state-basic-mode-p state)
              (%set-or-toggle
               (ntop.app.domain:app-state-basic-mode-p state)
               value))
        (return-from %transition-basic-mode (values state action nil))))
  (values state nil nil))

(defun %transition-pause (state action)
  (setf (ntop.app.domain:app-state-paused-p state)
        (%set-or-toggle (ntop.app.domain:app-state-paused-p state)
                        (ntop.app.domain:app-action-value action)))
  (values state nil
          (list :pause (ntop.app.domain:app-state-paused-p state))))

(defun %transition-history (state action)
  (values state nil
          (list :history
                (ntop.app.domain:app-action-kind action)
                (ntop.app.domain:app-action-value action))))

(defun %transition-help (state action)
  (declare (ignore action))
  (open-help-dialog state)
  (values state nil nil))

(defun %transition-search (state action)
  (case (ntop.app.domain:app-action-value action)
    (:help
     (setf (ntop.app.domain:app-state-active-dialog state) :help-search)
     (values state nil nil))
    (:process
     (focus-process-panel state :process-search)
     (values state nil nil))
    (otherwise (values state action nil))))

(defun %transition-dialog (state action)
  (let ((value (ntop.app.domain:app-action-value action)))
    (cond
      ((eq value :clear-expanded)
       (setf (ntop.app.domain:app-state-expanded-p state) nil)
       (values state nil nil))
      ((and (consp value) (eq (first value) :close))
       (when (eq (second value)
                 (ntop.app.domain:app-state-active-dialog state))
         (case (second value)
           (:help-search
            (setf (ntop.app.domain:app-state-active-dialog state) :help))
           (:help (close-help-dialog state))
           (otherwise
            (setf (ntop.app.domain:app-state-active-dialog state) nil))))
       (values state nil nil))
      ((eq value :close-process-panels)
       (close-process-panels state)
       (values state nil nil))
      ((eq value :process-sort)
       (if (and (null (ntop.app.domain:app-state-active-dialog state))
                (process-panel-open-p state :process-sort))
           (remhash :process-sort-background-p
                    (ntop.app.domain:app-state-widget-v-states state))
           (focus-process-panel state :process-sort))
       (values state nil nil))
      ((member value '(:process-kill :help :help-search)
               :test (function eq))
       (setf (ntop.app.domain:app-state-active-dialog state) value)
       (values state nil nil))
      (t (values state action nil)))))

(defparameter *application-action-rules*
  '((:navigation . %forward-transition)
    (:select . %transition-select)
    (:toggle-widget-v . %transition-widget-view)
    (:expand . %transition-expand)
    (:basic . %transition-basic-mode)
    (:pause . %transition-pause)
    (:zoom . %transition-history)
    (:history-scroll . %transition-history)
    (:return-to-now . %transition-history)
    (:help . %transition-help)
    (:search . %transition-search)
    (:dialog . %transition-dialog)
    (:toggle-process-grouping . %forward-transition)
    (:sort-processes . %forward-transition)
    (:reverse-process-sort . %forward-transition)
    (:toggle-process-tree . %forward-transition)
    (:toggle-process-tree-branch . %forward-transition)
    (:set-process-display-mode . %forward-transition)
    (:process-search . %forward-transition)
    (:process-terminate . %forward-transition)
    (:quit . %forward-transition)))

(defun transition-application-state (state action)
  (let* ((next-state (%copy-application-state state))
         (rule (assoc (ntop.app.domain:app-action-kind action)
                      *application-action-rules*
                      :test (function eq)))
         (handler (if rule
                      (symbol-function (cdr rule))
                      (symbol-function '%forward-transition))))
    (funcall handler next-state action)))
