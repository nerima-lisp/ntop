(in-package #:ntop.app.presentation)

(defparameter *basic-table-names*
  '((:disks . "Disks")
    (:process . "Processes")
    (:temperature . "Temperature")
    (:battery . "Battery")))

(defun %screen-basic-tables (config)
  "Return the tables of the basic layout from left to right."
  (append '(:disks :process :temperature)
          (when (and config
                     (ntop.shared.application:application-config-battery-p config))
            '(:battery))))

(defun %screen-basic-table-selection (state)
  "Return the table that the basic layout shows."
  (let ((selection
          (gethash :basic-table-selection
                   (ntop.app.domain:app-state-widget-v-states state))))
    (if (assoc selection *basic-table-names* :test #'eq)
        selection
        :process)))

(defun %screen-basic-focus (state)
  "Return the widget of the basic layout that takes the keys, shown or not."
  (let ((selected (ntop.app.domain:app-state-selected-widget state)))
    (if (member selected '(:cpu :memory :network :battery) :test #'eq)
        selected
        (%screen-basic-table-selection state))))

(defun %screen-basic-table-focused-p (state)
  (and (eq (%screen-basic-focus state) (%screen-basic-table-selection state))
       (not (eq (ntop.app.application::focused-process-panel state)
                :process-search))))

(defun %screen-basic-table-heading (state &optional config)
  "Return the names of the tables to the left and right of the shown table."
  (let* ((tables (%screen-basic-tables config))
         (index (or (position (%screen-basic-table-selection state) tables
                              :test #'eq)
                    0)))
    (flet ((name (offset)
             (cdr (assoc (nth (mod (+ index offset) (length tables)) tables)
                         *basic-table-names* :test #'eq))))
      (list (format nil "◄ ~A" (name -1))
            (format nil "~A ►" (name 1))))))

(ntop.ui:define-widget :basic-table-arrows
    (target rectangle state config series)
  (declare (ignore state))
  (let ((width (ntop.ui:rectangle-width rectangle))
        (height (ntop.ui:rectangle-height rectangle)))
    (when (and (plusp width) (plusp height))
      (let* ((available-width (max 0 (- width 2)))
             (right-text
               (ntop.ui:truncate-table-text
                (or (second series) "Temperature ►") available-width))
             (right-width (ntop.ui::chart-text-width right-text))
             (left-text
               (ntop.ui:truncate-table-text
                (or (first series) "◄ Disks")
                (max 0 (- available-width right-width))))
             (left-x (1+ (ntop.ui:rectangle-x rectangle)))
             (right-x
               (- (+ (ntop.ui:rectangle-x rectangle) width) right-width 1))
             (y (+ (ntop.ui:rectangle-y rectangle) (1- height)))
             (style
               (ntop.ui:presentation-theme-style
                (ntop.shared.application:application-config-theme config)
                (if (third series) :highlighted-border :text))))
        (loop for (text x offset) in (list (list left-text left-x -1)
                                           (list right-text right-x 1))
              unless (zerop (length text))
                do (cl-tty-kit:screen-write-string target x y text :style style)
                and collect
                    (ntop.ui:make-clickable-area
                     :rectangle
                     (ntop.ui:make-rectangle
                      :x x :y y
                      :width (ntop.ui::chart-text-width text) :height 1)
                     :action :basic-table-arrow :value offset))))))
