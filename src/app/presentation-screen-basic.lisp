(in-package #:ntop.app.presentation)

(defun %screen-basic-table-selection (state)
  (let ((selection
          (gethash :basic-table-selection
                   (ntop.app.domain:app-state-widget-v-states state))))
    (if (member selection (quote (:disks :process :temperature))
                :test (function eq))
        selection
        :process)))

(defun %screen-basic-table-heading (state)
  (case (%screen-basic-table-selection state)
    (:disks (list "◄ Temperature" "Processes ►"))
    (:process (list "◄ Disks" "Temperature ►"))
    (:temperature (list "◄ Processes" "Disks ►"))))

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
                :highlighted-border)))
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
