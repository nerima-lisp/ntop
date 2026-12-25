(in-package #:ntop.app.presentation)

(defstruct
    (help-state
     (:constructor make-help-state
                   (&key (selected-widget :process)
                         (query "")
                         (cursor-index (length query))
                         (search-active-p nil)
                         (scroll-offset 0)
                         (sectioned-p nil))))
  selected-widget
  query
  cursor-index
  search-active-p
  scroll-offset
  sectioned-p)

(defun %help-query-after-action (query cursor value)
  "Return QUERY and its CURSOR after the edit or cursor move VALUE."
  (let ((previous (ntop.ui:previous-text-cursor query cursor))
        (next (ntop.ui:next-text-cursor query cursor)))
    (flet ((replace-range (start end text)
             (let ((edited (concatenate 'string (subseq query 0 start) text
                                        (subseq query end)))
                   (position (+ start (length text))))
               (values edited
                       (if (plusp position)
                           (ntop.ui:next-text-cursor edited (1- position))
                           0)))))
      (if (stringp value)
          (replace-range cursor cursor value)
          (case value
            (:clear (values "" 0))
            (:delete-backward (replace-range previous cursor ""))
            (:delete-forward (replace-range cursor next ""))
            (:delete-word-backward
             (replace-range (ntop.ui:previous-word-cursor query cursor) cursor ""))
            (:cursor-start (values query 0))
            (:cursor-end (values query (length query)))
            (:left (values query previous))
            (:right (values query next))
            (otherwise (values query cursor)))))))

(defun %help-last-offset (state lines page-size)
  "Return the offset that shows the end of LINES in PAGE-SIZE rows."
  (max 0 (- (length lines) page-size
            (if (help-state-search-active-p state) 1 0))))

(defun %help-scroll-offset-after-query (state query page-size line-width)
  "Return the offset of STATE, moved up to the last page of the lines matching QUERY."
  (flet ((last-offset (query)
           (let ((searched (copy-help-state state)))
             (setf (help-state-query searched) query)
             (%help-last-offset searched
                                (%help-visible-lines searched :width line-width)
                                page-size))))
    (let ((offset (help-state-scroll-offset state))
          (current-last-offset (last-offset (help-state-query state))))
      (min (if (eq offset :end) current-last-offset (max 0 offset))
           current-last-offset
           (last-offset query)))))

(defun %help-scroll-offset-after-action
    (state offset value page-size line-width)
  (let* ((section-number (%help-action-section-number value))
         (lines (%help-visible-lines state :width line-width))
         (last-offset (%help-last-offset state lines page-size))
         (offset (if (eq offset :end) last-offset (max 0 offset)))
         (half-page (max 1 (floor page-size 2))))
    (if section-number
        (or (let ((position
                    (position (%help-section-header section-number)
                              lines :test #'string= :from-end t)))
              (when position (min last-offset position)))
            offset)
        (case value
          (:first-row 0)
          (:last-row :end)
          ((:up :scroll-up :previous-row) (max 0 (1- offset)))
          ((:down :scroll-down :next-row) (min last-offset (1+ offset)))
          (:page-up (max 0 (- offset page-size)))
          (:page-down (min last-offset (+ offset page-size)))
          (:half-page-up (max 0 (- offset half-page)))
          (:half-page-down (min last-offset (+ offset half-page)))
          (otherwise offset)))))

(defun help-state-transition (state action
                                  &key (page-size 10) line-width)
  (check-type state help-state)
  (check-type action ntop.app.domain:app-action)
  (check-type page-size (integer 1 *))
  (let* ((kind (ntop.app.domain:app-action-kind action))
         (value (ntop.app.domain:app-action-value action))
         (query (help-state-query state))
         (cursor-index (help-state-cursor-index state))
         (search-active-p (help-state-search-active-p state))
         (scroll-offset (help-state-scroll-offset state))
         (selected-widget (help-state-selected-widget state))
         (sectioned-p (help-state-sectioned-p state)))
    (cond
      ((and (eq kind :search) (eq value :help))
       (setf search-active-p t))
      ((and (eq kind :search) (eq value :submit))
       (setf search-active-p nil))
      ((or (eq kind :search)
           (and (eq kind :navigation)
                search-active-p
                (member value '(:left :right))))
       (multiple-value-bind (next-query next-cursor)
           (%help-query-after-action query cursor-index value)
         (unless (string= query next-query)
           (setf scroll-offset
                 (%help-scroll-offset-after-query
                  state next-query page-size line-width)))
         (setf query next-query
               cursor-index next-cursor)))
      ((eq kind :navigation)
       (when (%help-action-section-number value)
         (setf sectioned-p t))
       (setf scroll-offset
             (%help-scroll-offset-after-action
              state scroll-offset value page-size line-width))))
    (make-help-state :selected-widget selected-widget
                     :query query
                     :cursor-index cursor-index
                     :search-active-p search-active-p
                     :scroll-offset scroll-offset
                     :sectioned-p sectioned-p)))

;; Text copied from bottom 0.14.9 src/constants.rs HELP_TEXT.
(defun %help-section-header (number)
    (let ((section (assoc number (cdr *help-sections*))))
      (when section
        (format nil "~D - ~A" (first section) (second section)))))

  (defun %help-action-section-number (value)
    (when (and (consp value)
               (eq (first value) :help-section)
               (null (cddr value))
               (stringp (second value))
               (= (length (second value)) 1))
      (let ((character (char (second value) 0)))
        (when (char<= #\1 character #\9)
          (- (char-code character) (char-code #\0))))))

  (defun %help-line-matches-query-p (line query)
    (search query line :test #'char-equal))

  (defun %help-needle (state)
    "Return the text that the search of STATE looks for."
    (string-trim '(#\Space #\Tab #\Newline #\Return) (help-state-query state)))

  (defun %help-section-line-records (state)
    (let ((query (%help-needle state)))
      (if (zerop (length query))
          (let ((records nil))
            (dolist (section *help-sections*)
              (if (eq (first section) :contents)
                  (dolist (line (rest section))
                    (push (list line :text) records))
                (progn
                  (push (list "" :text) records)
                  (push (list (%help-section-header (first section)) :header)
                        records)
                  (dolist (line (cddr section))
                    (push (list line :text) records)))))
            (nreverse records))
        (let ((records nil)
              (matched-section-p nil))
          (dolist (section (cdr *help-sections*))
            (let* ((header (%help-section-header (first section)))
                   (header-match-p (%help-line-matches-query-p header query))
                   (matching-lines
                    (remove-if-not
                     (lambda (line)
                       (%help-line-matches-query-p line query))
                     (cddr section))))
              (when (or header-match-p matching-lines)
                (when matched-section-p
                  (push (list "" :text) records))
                (push (list header :header) records)
                (dolist (line matching-lines)
                  (push (list line :text) records))
                (setf matched-section-p t))))
          (nreverse records)))))

  (defun %help-wrap-line (text width)
    (if (or (null width)
            (<= (ntop.ui:measure-table-text text) width)
            (zerop (length text)))
        (list text)
      (loop with start = 0
            while (< start (length text))
            for end = (let ((end start)
                            (used 0))
                        (loop while (and (< end (length text))
                                         (<= (+ used
                                                (cl-tty-kit:char-width
                                                 (char text end)))
                                             width))
                              do (incf used
                                       (cl-tty-kit:char-width (char text end)))
                              (incf end))
                        (if (= end start) (1+ start) end))
            for break-at = (and (< end (length text))
                                (position #\Space text
                                          :start start :end (1+ end) :from-end t))
            for line-end = (if (and break-at (> break-at start))
                               break-at
                             end)
            collect (string-right-trim '(#\Space #\Tab)
                                       (subseq text start line-end))
            do (setf start
                     (if (and break-at (> break-at start))
                         (or (position-if-not
                              (lambda (character)
                                (find character '(#\Space #\Tab)))
                              text :start (1+ break-at))
                             (length text))
                       line-end)))))

  (defun %help-wrap-match (text needle width)
    "Return the lines of TEXT in WIDTH columns, each with its part of a match.
As in btm, only the first NEEDLE of TEXT matches, and it may go over several lines.
The part is its start and end in the line, or NIL."
    (let* ((match (and (plusp (length needle))
                       (search needle text :test #'char-equal)))
           (match-end (and match (+ match (length needle)))))
      (loop for end = 0 then (+ start (length line))
            for line in (%help-wrap-line text width)
            for start = (search line text :start2 end)
            for from = (and match (max 0 (- match start)))
            for to = (and match (min (length line) (- match-end start)))
            collect (list line (and match (< from to) (cons from to))))))

  (defun %help-styled-lines (state width)
    "Return the text, the style and the matching part of each line of the help."
    (loop with needle = (%help-needle state)
          for (text style) in (%help-section-line-records state)
          append (loop for (line match) in (%help-wrap-match text needle width)
                       collect (list line style match))))

  (defun %help-visible-lines (state &key width)
    (mapcar #'first (%help-styled-lines state width)))
  (defun help-dialog-width (columns)
    (check-type columns (integer 0 *))
    (let ((max-text-width
            (loop for line in (%help-visible-lines (make-help-state))
                  maximize (ntop.ui:measure-table-text line))))
      (if (<= columns max-text-width)
          columns
        ;; Keep both side margins even, as BTM does for its centered help dialog.
        (+ max-text-width (mod (- columns max-text-width) 2)))))


(defvar *screen-table-theme* :default)

(defun %help-write (target x y text style)
  (when (plusp (length text))
    (ntop.ui:write-text target x y text :style style)))

(defun %help-write-line (target x y width text style match selected-style)
  "Write TEXT with SELECTED-STYLE from the start to the end that MATCH holds, if any."
  (when (plusp width)
    (let* ((visible (ntop.ui:truncate-table-text text width))
           (match-start (min (length visible) (or (car match) (length visible))))
           (match-end (min (length visible) (or (cdr match) (length visible))))
           (prefix (subseq visible 0 match-start))
           (column (+ x (ntop.ui:measure-table-text prefix)))
           (selected-style (if (member :bold style)
                               (adjoin :bold selected-style)
                               selected-style)))
      (%help-write target x y prefix style)
      (when match
        (let ((hit (subseq visible match-start match-end)))
          (%help-write target column y hit selected-style)
          (incf column (ntop.ui:measure-table-text hit))
          (%help-write target
                       column
                       y
                       (subseq visible match-end)
                       style)))
      (%help-write target
                   (+ x (ntop.ui:measure-table-text visible))
                   y
                   (make-string
                    (max 0 (- width (ntop.ui:measure-table-text visible)))
                    :initial-element #\Space)
                   style))))

(defun %help-draw-search-line
    (target x y width state title-style text-style selected-style)
  "Draw the query from its start and clip it at WIDTH, even past the cursor."
  (let* ((query (help-state-query state))
         (cursor (help-state-cursor-index state))
         (cursor-end (ntop.ui:next-text-cursor query cursor))
         (limit (+ x width))
         (column x)
         (clipped-p nil))
    (flet ((put (text style)
             (loop for grapheme in (cl-tty-kit:string-graphemes text)
                   for next = (+ column (ntop.ui:chart-text-width grapheme))
                   do (setf clipped-p (or clipped-p (> next limit)))
                   until clipped-p
                   do (%help-write target column y grapheme style)
                      (setf column next))))
      (put "Search: " title-style)
      (put (subseq query 0 cursor) text-style)
      (cond ((< cursor (length query))
             (put (subseq query cursor cursor-end) selected-style)
             (put (subseq query cursor-end) text-style))
            (t (put " " selected-style)))
      (when (string= query "")
        (put " " text-style)
        (put "Type to search, Esc to close" (append text-style '(:dim))))
      (setf clipped-p nil)
      (put (make-string (max 0 (- limit column)) :initial-element #\Space)
           text-style))))

(ntop.ui:define-widget :help
                       (target rectangle state config series)
                       (declare (ignore series))
                       (let* ((state (or state (make-help-state)))
                              (theme
                               (string-downcase
                                (string
                                 (ntop.shared.application:application-config-theme
                                  config))))
                              (border-style
                               (screen-style theme :border))
                              (title-style
                               (screen-style theme :widget-title))
                              (text-style
                               (screen-style theme :text))
                              (header-style
                               (screen-style theme :table-header))
                              (selected-style
                               (screen-style theme :selected-text))
                              (x (ntop.ui:rectangle-x rectangle))
                              (y (ntop.ui:rectangle-y rectangle))
                              (width (ntop.ui:rectangle-width rectangle))
                              (height (ntop.ui:rectangle-height rectangle))
                              (search-active-p
                               (help-state-search-active-p state))
                              (content-width (max 0 (- width 3)))
                              (content-height
                               (max 0 (- height 2 (if search-active-p 1 0))))
                              (lines (%help-styled-lines state content-width))
                              (max-scroll-index
                               (max 0 (- (length lines) (max 0 (- height 2)))))
                              (offset
                               (if (eq (help-state-scroll-offset state) :end)
                                   max-scroll-index
                                   (min max-scroll-index
                                        (max 0 (help-state-scroll-offset state)))))
                              (visible-lines
                               (subseq lines
                                       offset
                                       (min (length lines)
                                            (+ offset content-height))))
                              (left-title " Help ")
                              (right-title " Esc to close "))
                         (when (and (plusp width) (plusp height))
                           (cl-tty-kit:screen-draw-box target
                               x
                               y
                               width
                               (max 0 (- height (if search-active-p 1 0)))
                               :border :single
                               :style border-style)
                           (%help-write target
                                        (1+ x)
                                        y
                                        (ntop.ui:truncate-table-text
                                         left-title
                                         (max 0 (- width 2)))
                                        title-style)
                           (when (>= width
                                     (+ 3
                                        (length left-title)
                                        (length right-title)))
                             (%help-write target
                                          (- (+ x width) 1 (length right-title))
                                          y
                                          right-title
                                          title-style))
                           (loop for (text style match) in visible-lines
                                 for row from (1+ y)
                                 do (%help-write-line
                                     target
                                     (1+ x)
                                     row
                                     content-width
                                     text
                                     (if (eq style :header)
                                         header-style
                                         text-style)
                                     match
                                     selected-style))
                           (when (and search-active-p (> height 2))
                             (%help-draw-search-line
                              target
                              x
                              (+ y height -1)
                              width
                              state
                              title-style
                              text-style
                              selected-style))
                           (let ((*screen-table-theme* theme))
                             (ntop.ui:draw-scroll-bar
                              target
                              (ntop.ui:make-rectangle :x x
                                                      :y (1+ y)
                                                      :width (max 0 (1- width))
                                                      :height (max 0 (- height 2)))
                              max-scroll-index
                              content-height
                              offset)))
                         nil))
