(in-package #:ntop.process.presentation)

(defparameter *process-search-option-labels*
  '((#+darwin "Case(F1)" #-darwin "Case(Alt+C)"
     process-search-field-state-case-sensitive-p)
    (#+darwin "Whole(F2)" #-darwin "Whole(Alt+W)"
     process-search-field-state-whole-word-p)
    (#+darwin "Regex(F3)" #-darwin "Regex(Alt+R)"
     process-search-field-state-regex-p)))

(defun %process-search-visible-range (query cursor width)
  "Return the start and end of the clusters of QUERY that are visible in WIDTH columns
around CURSOR, and how many columns they take.
Only clusters near CURSOR are measured, however long QUERY is."
  (let* ((length (length query))
         (cursor (min length (max 0 cursor)))
         (visible-width
          (if (and (< cursor length) (plusp width)) width
              (max 0 (1- width))))
         (before nil)
         (after nil)
         (start length)
         (used 0))
    (flet ((columns (bounds)
             (ntop.ui:chart-text-width (subseq query (car bounds) (cdr bounds)))))
      (cl-tty-kit:do-grapheme-boundaries (from to query)
        (if (<= to cursor)
            (push (cons from to) before)
            (push (cons from to) after)))
      (setf after (nreverse after))
      (when after
        (setf start (car (first after))))
      (loop with room = (max 0 (1- width))
            while before
            do (decf room (columns (first before)))
            while (>= room 0)
            do (push (pop before) after)
               (setf start (car (first after))))
      (loop with end = start
            for bounds in after
            for columns = (columns bounds)
            while (<= (+ used columns) visible-width)
            do (incf used columns)
               (setf end (cdr bounds))
            finally (return (values start end used))))))

(defun %process-search-query-style (state theme start end)
  "Return the style of the cluster from START to END, which may hold the cursor."
  (ntop.ui:presentation-theme-style
   theme
   (if (and (process-search-field-state-focused-p state)
            (<= start (process-search-field-state-cursor-index state) (1- end)))
       :selected-text
       :text)))

(defun %process-search-write-query (target x y width state theme)
  (let* ((query (%process-search-query state))
         (cursor (process-search-field-state-cursor-index state))
         (prefix
          (cond
            ((>= width 4) "> ")
            ((>= width 3) ">")
            (t "")))
         (query-x (+ x (length prefix)))
         (available-width (max 0 (- width 2 (length prefix)))))
    (when
      (plusp (length prefix))
      (ntop.ui:write-text target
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
      (%process-search-visible-range query cursor available-width)
      (cl-tty-kit:do-grapheme-boundaries (from to query :start start :end end)
        (let ((cluster (subseq query from to)))
          (ntop.ui:write-text
           target query-x y cluster
           :style (%process-search-query-style state theme from to))
          (incf query-x (ntop.ui:chart-text-width cluster))))
      (when
        (and (process-search-field-state-focused-p state)
             (= cursor (length query))
             (< used available-width))
        (ntop.ui:write-text target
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
      (ntop.ui:write-text target draw-x y visible :style style)
      (incf draw-x visible-width)
      (decf remaining-width visible-width))
    when
    (and (< index (1- (length *process-search-option-labels*)))
         (>= remaining-width 2))
    do
    (ntop.ui:write-text target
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
      (ntop.ui:write-text target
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
      (ntop.ui:write-text target (+ x (- width 15)) y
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
                (ntop.ui:write-text target edge (+ y row) "│"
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
