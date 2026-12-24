(in-package #:ntop.process.presentation)

(defparameter *process-search-option-labels*
  '((#+darwin "Case(F1)" #-darwin "Case(Alt+C)"
     process-search-field-state-case-sensitive-p)
    (#+darwin "Whole(F2)" #-darwin "Whole(Alt+W)"
     process-search-field-state-whole-word-p)
    (#+darwin "Regex(F3)" #-darwin "Regex(Alt+R)"
     process-search-field-state-regex-p)))

(defun %process-search-cluster-width (query start end)
  (if (= 1 (- end start))
      (cl-tty-kit:char-width (char query start))
      (ntop.ui:chart-text-width
       (ntop.ui:grapheme-cell-text (subseq query start end)))))

(defun %process-search-columns (query)
  "Return the index and the column of each cluster of QUERY and of its end.
The third value is the number of clusters."
  (let* ((size (1+ (length query)))
         (indices (make-array size :element-type '(unsigned-byte 32)))
         (columns (make-array size :element-type '(unsigned-byte 32)))
         (count 0)
         (column 0))
    (cl-tty-kit:do-grapheme-boundaries (start end query)
      (setf (aref indices count) start
            (aref columns count) column)
      (incf column (%process-search-cluster-width query start end))
      (incf count))
    (setf (aref indices count) (length query)
          (aref columns count) column)
    (values indices columns count)))

(defun %process-search-visible-range
    (query cursor width &key (start 0) (direction :right))
  "Return the start, the end, and the columns of the part of QUERY in WIDTH.
START is the previous start. As in btm, the view moves only when the cursor
leaves it, or when it moves to the left onto the first cluster."
  (multiple-value-bind (indices columns count) (%process-search-columns query)
    (let* ((limit (1+ count))
           (cursor-cell (position (min (length query) (max 0 cursor)) indices
                                  :end limit :test #'<=))
           (cursor-column (aref columns cursor-cell))
           (cursor-end (if (< cursor-cell count)
                           (aref columns (1+ cursor-cell))
                           (1+ cursor-column)))
           (current (position start indices :end count)))
      (flet ((shows-cursor-p (cell)
               (<= (aref columns cell) cursor-column cursor-end
                   (+ (aref columns cell) width))))
        (let* ((first-cell
                 (cond
                   ((and current
                         (eq direction :left)
                         (< cursor-column (aref columns (1+ current))))
                    cursor-cell)
                   ((and current (shows-cursor-p current)) current)
                   (t (or (loop for cell below limit
                                when (shows-cursor-p cell)
                                  return cell)
                          0))))
               (first-column (aref columns first-cell))
               (end-cell (position (+ first-column width) columns
                                   :end limit :test #'>= :from-end t)))
          (values (aref indices first-cell)
                  (aref indices end-cell)
                  (- (aref columns end-cell) first-column)))))))

(defun %process-search-view (state query width)
  "Return the visible range of QUERY and keep its start in STATE for the next frame."
  (if (process-search-field-state-focused-p state)
      (multiple-value-bind (start end used)
          (%process-search-visible-range
           query (process-search-field-state-cursor-index state) width
           :start (if (= width (process-search-field-state-view-width state))
                      (process-search-field-state-view-start state)
                      0)
           :direction (process-search-field-state-cursor-direction state))
        (setf (process-search-field-state-view-start state) start
              (process-search-field-state-view-width state) width)
        (values start end used))
      (%process-search-visible-range query 0 width)))

(defun %process-search-query-style (state theme start end index)
  (cond
    ((and (process-search-field-state-focused-p state)
          (= index (process-search-field-state-cursor-index state)))
     (ntop.ui:presentation-theme-style
       theme
       :selected-text))
    ((and (>= index start) (< index end))
     (ntop.ui:presentation-theme-style
       theme
       :invalid-query))
    (t
     (ntop.ui:presentation-theme-style
       theme
       :text))))

(defun %process-search-write-query (target x y width state theme)
  (let* ((query (%process-search-query state))
         (error
          (ntop.process.application:process-search-state-syntax-error
           (process-search-field-state-application-state state)))
         (cursor (process-search-field-state-cursor-index state))
         (error-start
          (if error
              (min (length query)
                   (ntop.process.domain:process-search-syntax-error-start-offset
                    error))
            -1))
         (error-end
          (if error
              (min (length query)
                   (ntop.process.domain:process-search-syntax-error-end-offset
                    error))
            -1))
         (prefix
          (cond
            ((>= width 4) "> ")
            ((>= width 3) ">")
            (t "")))
         (query-x (+ x (length prefix)))
         (available-width (max 0 (- width 2 (length prefix)))))
    (when
      (plusp (length prefix))
      (cl-tty-kit:screen-write-string target
                                      x
                                      y
                                      prefix
                                      :style
                                      (ntop.ui:presentation-theme-style
                                        theme
                                        (if (process-search-field-state-focused-p
                                             state) :table-header
                                          :text))))
    (multiple-value-bind
      (start end used)
      (%process-search-view state query available-width)
      (loop for (index next) on (cl-tty-kit:grapheme-boundaries
                                 query :start start :end end)
            while next
            for text = (ntop.ui:grapheme-cell-text (subseq query index next))
            do (cl-tty-kit:screen-write-string
                target query-x y text
                :style (%process-search-query-style
                        state theme error-start error-end index))
               (incf query-x (ntop.ui:chart-text-width text)))
      (when
        (and (process-search-field-state-focused-p state)
             (= cursor (length query))
             (< used available-width))
        (cl-tty-kit:screen-write-string target
                                        query-x
                                        y
                                        " "
                                        :style
                                        (ntop.ui:presentation-theme-style
                                          theme
                                          :selected-text))))))

(defun %process-search-write-options (target x y width state theme)
  (loop
    with
    draw-x
    =
    x
    with
    remaining-width
    =
    width
    for
    (label accessor)
    in
    *process-search-option-labels*
    for
    index
    from
    0
    for
    style
    =
    (ntop.ui:presentation-theme-style
      theme
      (if (funcall (symbol-function accessor) state) :selected-text
        :text))
    for
    visible
    =
    (ntop.ui:truncate-table-text label remaining-width)
    for
    visible-width
    =
    (ntop.ui:measure-table-text visible)
    do
    (when
      (plusp visible-width)
      (cl-tty-kit:screen-write-string target draw-x y visible :style style)
      (incf draw-x visible-width)
      (decf remaining-width visible-width))
    when
    (and (< index (1- (length *process-search-option-labels*)))
         (>= remaining-width 2))
    do
    (cl-tty-kit:screen-write-string target
                                    draw-x
                                    y
                                    "  "
                                    :style
                                    (ntop.ui:presentation-theme-style
                                      theme
                                      :text))
    (incf draw-x 2)
    (decf remaining-width 2)))

(defun %process-search-write-error (target x y width state theme)
  (let* ((error
          (ntop.process.application:process-search-state-syntax-error
           (process-search-field-state-application-state state)))
         (message
          (and error
               (ntop.process.domain:process-search-syntax-error-message
                error)))
         (visible
          (and message (ntop.ui:truncate-table-text message width))))
    (when
      (and visible (plusp (ntop.ui:measure-table-text visible)))
      (cl-tty-kit:screen-write-string target
                                      x
                                      y
                                      visible
                                      :style
                                      (ntop.ui:presentation-theme-style
                                        theme
                                        :invalid-query)))))

(defun %draw-process-search-box (target rectangle style)
  (let ((x (ntop.ui:rectangle-x rectangle))
        (y (ntop.ui:rectangle-y rectangle))
        (width (ntop.ui:rectangle-width rectangle)))
    (cl-tty-kit:screen-draw-box target x y width
                                (ntop.ui:rectangle-height rectangle)
                                :border :single
                                :style style)
    (when (>= width 16)
      (cl-tty-kit:screen-write-string target (+ x (- width 15)) y
                                      " Esc to close "
                                      :style style))))

(defun %draw-process-search-field (target rectangle state config)
  (let* ((theme (ntop.shared.application:application-config-theme config))
         (error
          (ntop.process.application:process-search-state-syntax-error
           (process-search-field-state-application-state state)))
         (focused-p (process-search-field-state-focused-p state))
         (basic-p
          (ntop.shared.application:application-config-basic-p config))
         (x (ntop.ui:rectangle-x rectangle))
         (y (ntop.ui:rectangle-y rectangle))
         (width (ntop.ui:rectangle-width rectangle))
         (height (ntop.ui:rectangle-height rectangle))
         (border-style
          (ntop.ui:presentation-theme-style
            theme
            (cond
              (error :invalid-query)
              (focused-p :highlighted-border)
              (t :border)))))
    (when (and (plusp width) (plusp height))
      (if basic-p
          (when focused-p
            (dolist (edge (list x (+ x width -1)))
              (dotimes (row height)
                (cl-tty-kit:screen-write-string target edge (+ y row) "│"
                                                :style border-style))))
          (%draw-process-search-box target rectangle border-style))
      (loop for write in (list
                          (lambda (row)
                            (%process-search-write-query
                             target (1+ x) row width state theme))
                          (lambda (row)
                            (%process-search-write-error
                             target (1+ x) row (max 0 (- width 2)) state theme))
                          (lambda (row)
                            (%process-search-write-options
                             target (1+ x) row (max 0 (- width 2)) state theme)))
            for row from (if basic-p 0 1)
              below (if basic-p height (1- height))
            do (funcall write (+ y row))))))

(ntop.ui:define-widget :process-search
                       (target rectangle state config series)
                       (declare (ignore series))
                       (%draw-process-search-field target
                                                   rectangle
                                                   (or state
                                                       (make-process-search-field-state
                                                        :config
                                                        config))
                                                   config)
                       nil)
