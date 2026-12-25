(in-package #:ntop.ui)

(defgeneric draw-table-text (target x y text role)
  (:documentation
   "Draw TEXT at 0-based cell X/Y; roles :NORMAL, :DISABLED, :HEADER, :SELECTED, :TITLE."))
(defgeneric draw-table-background (target rectangle role))
(defmethod draw-table-background (target rectangle role)
  (let* ((left (max 0 (rectangle-x rectangle)))
         (top (max 0 (rectangle-y rectangle)))
         (right (max left
                     (+ (rectangle-x rectangle)
                        (max 0 (rectangle-width rectangle)))))
         (bottom (max top
                      (+ (rectangle-y rectangle)
                         (max 0 (rectangle-height rectangle)))))
         (blank-line (make-string (- right left) :initial-element #\Space)))
    (loop for y from top below bottom
          do (draw-table-text target left y blank-line role))))

(defstruct
    (table-config
     (:constructor make-table-config
                   (&key columns
                         title
                         (show-header-p t)
                         empty-message
                         (show-scroll-position-p nil)
                         (right-to-left-p nil)
                         sort-column
                         (sort-order :ascending)
                         (selectable-p t)
                         (scroll-bar-p nil)
                         (focused-p t)
                         (show-current-entry-when-unfocused-p t)
                         row-disabled-p)))
  columns
  title
  show-header-p
  empty-message
  show-scroll-position-p
  right-to-left-p
  sort-column
  sort-order
  selectable-p
  scroll-bar-p
  focused-p
  show-current-entry-when-unfocused-p
  row-disabled-p)

(defstruct
    (table-state
     (:constructor make-table-state (&key (selected-index 0) (scroll-offset 0))))
  selected-index
  scroll-offset)

(defun format-table-title (title selected-index item-count width show-scroll-p)
  (when title
    (check-type title string)
    (check-type selected-index (integer 0 *))
    (check-type item-count (integer 0 *))
    (check-type width (integer 0 *))
    (if show-scroll-p
        (let ((with-position
               (format nil "~A(~D of ~D) " title (1+ selected-index) item-count)))
          (if (<= (measure-table-text with-position) width)
              with-position
              title))
        title)))

(defun table-visible-window (state item-count viewport-height)
  (check-type item-count (integer 0 *))
  (check-type viewport-height (integer 0 *))
  (let* ((selected-index
          (if (zerop item-count)
              0
              (min (max 0 (table-state-selected-index state)) (1- item-count))))
         (offset (min (max 0 (table-state-scroll-offset state)) item-count)))
    (setf (table-state-selected-index state) selected-index)
    (unless (zerop viewport-height)
      (when (< selected-index offset)
        (setf offset selected-index))
      (when (>= selected-index (+ offset viewport-height))
        (setf offset (1+ (- selected-index viewport-height))))
      (setf offset (min offset (max 0 (- item-count viewport-height)))))
    (setf (table-state-scroll-offset state) offset)
    (values offset (min item-count (+ offset viewport-height)))))

(defun move-table-selection (state amount item-count viewport-height)
  (check-type amount integer)
  (check-type item-count (integer 0 *))
  (setf (table-state-selected-index state) (if (zerop item-count)
                                               0
                                               (min
                                                (max 0
                                                     (+ (table-state-selected-index state)
                                                        amount))
                                                (1- item-count))))
  (table-visible-window state item-count viewport-height)
  (table-state-selected-index state))

(defun table-cell-within-width (text width &optional (pad-p t))
  (check-type text string)
  (check-type width (integer 0 *))
  (let* ((visible (chart-truncate-text text width))
         (padding (- width (chart-text-width visible))))
    (if (and pad-p (plusp padding))
        (concatenate 'string visible (make-string padding :initial-element #\Space))
        visible)))

(defun table-header-text (column config)
  (let ((header (table-column-header column)))
    (if (and (table-column-sortable-p column)
             (eql (table-column-id column) (table-config-sort-column config)))
        (concatenate 'string
                     header
                     (if (eq (table-config-sort-order config) :descending)
                         "▼"
                         "▲"))
        header)))

(defun table-click-area (x y width value action &optional (height 1))
  (when (and (plusp width) (plusp height))
    (make-clickable-area :rectangle
                         (make-rectangle :x x :y y :width width :height height)
                         :action
                         action
                         :value
                         value)))

(defun %draw-table-title (target rectangle config selected-index item-count)
  (let ((title
          (format-table-title (table-config-title config)
                              selected-index
                              item-count
                              (rectangle-width rectangle)
                              (table-config-show-scroll-position-p config))))
    (draw-table-text target
                     (rectangle-x rectangle)
                     (rectangle-y rectangle)
                     (truncate-table-text title (rectangle-width rectangle))
                     :title)))

(defun %draw-table-header (target rectangle header-y config columns layout)
  (let ((areas nil))
    (draw-table-background
     target
     (make-rectangle :x (rectangle-x rectangle)
                     :y header-y
                     :width (rectangle-width rectangle)
                     :height 1)
     :header)
    (dolist (column-layout layout areas)
      (let* ((column
               (find (table-column-layout-id column-layout)
                     columns
                     :key
                     (function table-column-id)
                     :test
                     (function eql)))
             (x (+ (rectangle-x rectangle) (table-column-layout-x column-layout)))
             (width (table-column-layout-width column-layout)))
        (draw-table-text target
                         x
                         header-y
                         (table-cell-within-width (table-header-text column config) width nil)
                         :header)
        (when (table-column-sortable-p column)
          (let* ((right-edge (+ (rectangle-x rectangle) (rectangle-width rectangle)))
                 (click-width (min (1+ width) (- right-edge x))))
            (push (table-click-area x
                                    header-y
                                    click-width
                                    (table-column-id column)
                                    :sort-column)
                  areas)))))))

(defun %draw-table-row (target x y width config columns layout row selected-p)
  (when selected-p
    (draw-table-background target
                           (make-rectangle :x x :y y :width width :height 1)
                           :selected))
  (dolist (column-layout layout)
    (let ((column
            (find (table-column-layout-id column-layout)
                  columns
                  :key
                  (function table-column-id)
                  :test
                  (function eql))))
      (draw-table-text target
                       (+ x (table-column-layout-x column-layout))
                       y
                       (table-cell-within-width (table-column-cell-text column row)
                                                (table-column-layout-width column-layout))
                       (cond
                         (selected-p :selected)
                         ((and (table-config-row-disabled-p config)
                               (funcall (table-config-row-disabled-p config) row))
                          :disabled)
                         (t :normal))))))

(defun %draw-table-rows (target body content-width state config rows columns layout)
  (let ((areas nil))
    (multiple-value-bind (start-index end-index)
        (table-visible-window state (length rows) (rectangle-height body))
      (loop for row-index from start-index below end-index
            for row in (nthcdr start-index rows)
            for y from (rectangle-y body)
            do (%draw-table-row target
                                (rectangle-x body)
                                y
                                content-width
                                config
                                columns
                                layout
                                row
                                (and (table-config-selectable-p config)
                                     (= row-index (table-state-selected-index state))
                                     (or (table-config-focused-p config)
                                         (table-config-show-current-entry-when-unfocused-p
                                          config))))
               (when (table-config-selectable-p config)
                 (push (table-click-area (rectangle-x body)
                                         y
                                         (rectangle-width body)
                                         row-index
                                         :select-row)
                       areas)))
      (let* ((drawn-height (- end-index start-index))
             (blank-area
               (and rows
                    (table-config-selectable-p config)
                    (table-click-area (rectangle-x body)
                                      (+ (rectangle-y body) drawn-height)
                                      (rectangle-width body)
                                      (1- (length rows))
                                      :select-last-row
                                      (- (rectangle-height body) drawn-height)))))
        (when blank-area
          (push blank-area areas))))
    areas))

(defun draw-table (target rectangle state config rows)
  (check-type state table-state)
  (check-type config table-config)
  (let* ((row-list (coerce rows (quote list)))
         (columns (coerce (table-config-columns config) (quote list)))
         (title-row-p (not (null (table-config-title config))))
         (title-height (if title-row-p 1 0))
         (empty-message-p (and (null row-list) (table-config-empty-message config)))
         (header-row-p
           (and (table-config-show-header-p config)
                (> (- (rectangle-height rectangle) title-height) 1)
                (not empty-message-p)))
         (header-height (if header-row-p 1 0))
         (body-y (+ (rectangle-y rectangle) title-height header-height))
         (body-height
           (max 0 (- (rectangle-height rectangle)
                     title-height
                     header-height)))
         (body
           (make-rectangle :x (rectangle-x rectangle)
                           :y body-y
                           :width (rectangle-width rectangle)
                           :height body-height))
         (content-width
           (if (table-config-scroll-bar-p config)
               (max 0 (1- (rectangle-width rectangle)))
               (rectangle-width rectangle)))
         (selected-index
           (progn
             (table-visible-window state (length row-list) body-height)
             (table-state-selected-index state)))
         (layout
           (compute-table-layout columns
                                 content-width
                                 :right-to-left-p
                                 (table-config-right-to-left-p config)
                                 :rows
                                 row-list))
         (areas nil))
    (draw-table-background target
                           (make-rectangle :x (rectangle-x rectangle)
                                           :y (+ (rectangle-y rectangle) title-height)
                                           :width (rectangle-width rectangle)
                                           :height (max 0 (- (rectangle-height rectangle)
                                                             title-height)))
                           :normal)
    (when title-row-p
      (%draw-table-title target rectangle config selected-index (length row-list)))
    (when header-row-p
      (setf areas
            (%draw-table-header target
                                rectangle
                                (+ (rectangle-y rectangle) title-height)
                                config
                                columns
                                layout)))
    (when (and empty-message-p (plusp body-height))
      (draw-table-text target
                       (rectangle-x rectangle)
                       body-y
                       (truncate-table-text empty-message-p content-width)
                       :normal))
    (setf areas
          (nconc (%draw-table-rows target body content-width state config
                                   row-list columns layout)
                 areas))
    (when (table-config-scroll-bar-p config)
      (draw-scroll-bar target
                       body
                       (length row-list)
                       body-height
                       (table-state-selected-index state)))
    (nreverse areas)))

(define-widget :table
               (target rectangle state config series)
               (draw-table target rectangle state config series))
