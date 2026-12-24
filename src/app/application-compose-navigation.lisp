(in-package #:ntop.app.application)

  (defun %layout-widgets-for-state (state config columns rows)
    (ntop.app.presentation::%screen-layout-placements
     columns
     rows
     state
     (ntop.app.presentation::%screen-layout-mode state config)))

  (defun %layout-widget-base (widget)
    (case widget ((:cpu :memory :network :disks :temperature :process) widget)
      (:disk :disks)
      (:process-table :process)
      (:gpu :memory)
      ((:temperature-graph :battery) :temperature)
      (:disk-io-graph :disks) (:cpu-container :cpu)))

  (defun %widget-center-x (rectangle)
    (+ (ntop.ui:rectangle-x rectangle) (/ (ntop.ui:rectangle-width rectangle) 2)))

  (defun %widget-center-y (rectangle)
    (+ (ntop.ui:rectangle-y rectangle) (/ (ntop.ui:rectangle-height rectangle) 2)))

  (defun %same-row-p (left right)
    (< (max (ntop.ui:rectangle-y left) (ntop.ui:rectangle-y right))
       (min (+ (ntop.ui:rectangle-y left) (ntop.ui:rectangle-height left))
            (+ (ntop.ui:rectangle-y right) (ntop.ui:rectangle-height right)))))

  (defun %column-gap (source target)
    "Return how far the center of SOURCE lies outside the columns of TARGET."
    (let ((center (%widget-center-x source))
          (left (ntop.ui:rectangle-x target)))
      (max 0
           (- left center)
           (- center (+ left (ntop.ui:rectangle-width target))))))

  (defun %navigation-score (source target direction)
    (let ((dx (- (%widget-center-x (cdr target)) (%widget-center-x (cdr source))))
          (dy (- (%widget-center-y (cdr target)) (%widget-center-y (cdr source)))))
      (case direction
        (:left
         (when (and (minusp dx) (%same-row-p (cdr source) (cdr target)))
           (list (abs dy) (- dx))))
        (:right
         (when (and (plusp dx) (%same-row-p (cdr source) (cdr target)))
           (list (abs dy) dx)))
        (:up
         (when (minusp dy)
           (list (%column-gap (cdr source) (cdr target)) (abs dx))))
        (:down
         (when (plusp dy)
           (list (%column-gap (cdr source) (cdr target)) (abs dx)))))))

  (defun %navigation-score-before-p (left right)
    (or (< (first left) (first right))
        (and (= (first left) (first right)) (< (second left) (second right)))))

  (defun %navigation-origin (rectangle panel direction)
    "Return the edge of the Processes RECTANGLE from which PANEL moves in DIRECTION."
    (flet ((edge (x)
             (ntop.ui:make-rectangle
              :x x :y (ntop.ui:rectangle-y rectangle)
              :width 0 :height (ntop.ui:rectangle-height rectangle))))
      (cond
        ((null panel) rectangle)
        ((eq direction :right)
         (edge (+ (ntop.ui:rectangle-x rectangle)
                  (ntop.ui:rectangle-width rectangle))))
        ((or (eq direction :left) (eq panel :process-sort))
         (edge (ntop.ui:rectangle-x rectangle)))
        (t rectangle))))

  (defun %select-layout-neighbor (state config columns rows direction)
    (let* ((layout (%layout-widgets-for-state state config columns rows))
           (widgets
            (remove-if-not
             (lambda (entry)
               (%layout-widget-base (car entry)))
             layout))
           (selected
            (%layout-widget-base (ntop.app.domain:app-state-selected-widget state)))
           (source
             (find selected
                   widgets
                   :key (lambda (entry)
                          (%layout-widget-base (car entry)))
                   :test #'eq))
           (list-side
             (and (eq selected :cpu)
                  (eq (gethash :screen-selection-id
                               (ntop.app.domain:app-state-widget-v-states state))
                      :cpu-legend)
                  (%cpu-list-side state config columns rows)))
           (origin
             (and source
                  (cons (car source)
                        (if list-side
                            (%navigation-origin (cdr source) :cpu-legend list-side)
                            (%navigation-origin
                             (cdr source) (focused-process-panel state)
                             direction)))))
           (candidate nil)
           (candidate-score nil))
      (when source
        (dolist (entry widgets)
          (unless (eq entry source)
            (let ((score (%navigation-score origin entry direction)))
              (when
                  (and score
                       (or (null candidate-score)
                           (%navigation-score-before-p score candidate-score)))
                (setf candidate entry
                      candidate-score score)))))
        (when candidate
          (setf (ntop.app.domain:app-state-selected-widget state) (%layout-widget-base
                                                                   (car candidate)))))
      state))

  (defun %cpu-list-side (state config columns rows)
    (when (ntop.app.presentation::%screen-cpu-list-height
           columns rows state
           (ntop.app.presentation::%screen-layout-mode state config)
           config)
      (if (ntop.shared.application:application-config-cpu-left-legend-p config)
          :left
          :right)))

  (defun %opposite-side (side)
    (case side (:left :right) (:right :left)))

  (defun %move-within-cpu (states direction list-side)
    (let ((current (if (eq (gethash :screen-selection-id states) :cpu-legend)
                       :cpu-legend
                       :cpu)))
      (when (and list-side
                 (eq direction (if (eq current :cpu)
                                   list-side
                                   (%opposite-side list-side))))
        (setf (gethash :screen-selection-id states)
              (if (eq current :cpu) :cpu-legend :cpu)))))

  (defun %select-widget-neighbor (state config columns rows direction)
    (let* ((states (ntop.app.domain:app-state-widget-v-states state))
           (before (ntop.app.domain:app-state-selected-widget state)))
      (%select-layout-neighbor state config columns rows direction)
      (let ((after (ntop.app.domain:app-state-selected-widget state)))
        (unless (eq before after)
          (let ((list-side (and (eq after :cpu)
                                (%cpu-list-side state config columns rows))))
            (%blur-process-panels state)
            (setf (gethash :screen-selection-id states)
                  (if (and list-side
                           (eq direction (%opposite-side list-side)))
                      :cpu-legend
                      after)))))))

  (defun %open-process-panel (state panel)
    (and (process-panel-open-p state panel) panel))

  (defun %process-focus-neighbor (state direction)
    "Return the part of Processes that DIRECTION reaches from the focused part, or NIL."
    (let ((part (or (focused-process-panel state) :process)))
      (case direction
        (:left (and (eq part :process) (%open-process-panel state :process-sort)))
        (:right (and (eq part :process-sort) :process))
        (:up (and (eq part :process-search) :process))
        (:down (and (not (eq part :process-search))
                    (%open-process-panel state :process-search))))))

  (defun %focus-process-part (state config part)
    (%blur-process-panels state)
    (unless (eq part :process)
      (focus-process-panel state part)
      (when (eq part :process-search)
        (%focus-process-search-field state config))))

  ;; btm 0.15.0 src/options/config/layout.rs gives the sort list one third of
  ;; the Processes width when it links widgets, whatever width it is drawn with.
  (defparameter *process-sort-width-share* 1/3)

  (defun %above-process-sort-p (state config columns rows widget)
    (let ((layout (%layout-widgets-for-state state config columns rows)))
      (flet ((extent (base)
               (let ((rectangle
                       (cdr (find base layout
                                  :key (lambda (entry)
                                         (%layout-widget-base (car entry)))
                                  :test #'eq))))
                 (and rectangle
                      (list (ntop.ui:rectangle-x rectangle)
                            (+ (ntop.ui:rectangle-x rectangle)
                               (ntop.ui:rectangle-width rectangle))))))
             (overlap (start end other-start other-end)
               (max 0 (- (min end other-end) (max start other-start)))))
        (let ((above (extent widget))
              (process (extent :process)))
          (when (and above process)
            (destructuring-bind (start end) process
              (let ((border
                      (+ start (* *process-sort-width-share* (- end start)))))
                (> (overlap (first above) (second above) start border)
                   (overlap (first above) (second above) border end)))))))))

  (defun %move-widget-focus (state config columns rows direction)
    (let* ((states (ntop.app.domain:app-state-widget-v-states state))
           (before (%layout-widget-base
                    (ntop.app.domain:app-state-selected-widget state)))
           (part (and (eq before :process)
                      (%process-focus-neighbor state direction))))
      (cond
        (part (%focus-process-part state config part))
        ((and (eq before :cpu)
              (%move-within-cpu
               states direction (%cpu-list-side state config columns rows))))
        (t
         (%select-widget-neighbor state config columns rows direction)
         (when (and (eq direction :down)
                    (not (eq before :process))
                    (eq (ntop.app.domain:app-state-selected-widget state) :process)
                    (process-panel-open-p state :process-sort)
                    (%above-process-sort-p state config columns rows before))
           (%focus-process-part state config :process-sort))))))

  (defun %basic-focus-neighbor (state direction)
    "Return the widget above or beside the focus in basic mode, or NIL.
Left and right of a table are other tables, which %STEP-BASIC-TABLE shows."
    (let ((table (ntop.app.presentation::%screen-basic-table-selection state)))
      (case (ntop.app.presentation::%screen-basic-focus state)
        (:cpu (and (eq direction :down) :memory))
        (:memory (case direction (:up :cpu) (:right :network) (:down table)))
        (:network (case direction (:up :cpu) (:left :memory) (:down table)))
        (otherwise (and (eq direction :up) :memory)))))

  (defun %focus-basic-widget (state widget)
    (%blur-process-panels state)
    (setf (ntop.app.domain:app-state-selected-widget state) widget
          (gethash :screen-selection-id
                   (ntop.app.domain:app-state-widget-v-states state))
          widget))

  (defun %move-basic-focus (state config direction)
    (let* ((focus (ntop.app.presentation::%screen-basic-focus state))
           (panel (focused-process-panel state))
           (part (and (eq focus :process)
                      (%process-focus-neighbor state direction)))
           (neighbor (%basic-focus-neighbor state direction)))
      (cond
        (part (%focus-process-part state config part))
        (neighbor (%focus-basic-widget state neighbor))
        ((and (member direction '(:left :right) :test #'eq)
              (not (member focus '(:cpu :memory :network) :test #'eq)))
         (%focus-basic-widget
          state
          (%step-basic-table state config focus (if (eq direction :left) -1 1)))
         (when (and (null panel)
                    (eq focus :disks)
                    (eq direction :right)
                    (process-panel-open-p state :process-sort))
           (%focus-process-part state config :process-sort))))))

  (defun %navigation-direction (state action)
    (when (eq (ntop.app.domain:app-action-kind action) :navigation)
      (let* ((value (ntop.app.domain:app-action-value action))
             (direction
               (cond
                 ((null (ntop.app.domain:app-state-active-dialog state)) value)
                 ((and (focused-process-panel state)
                       (consp value)
                       (eq (first value) :move-widget))
                  (second value)))))
        (and (member direction '(:left :right :up :down) :test #'eq)
             direction))))

  (defun %apply-layout-navigation (state action config columns rows)
    (let ((direction (%navigation-direction state action)))
      (when direction
        (if (or (ntop.app.domain:app-state-basic-mode-p state)
                (ntop.shared.application:application-config-basic-p config))
            (%move-basic-focus state config direction)
            (%move-widget-focus state config columns rows direction))))
    state)
