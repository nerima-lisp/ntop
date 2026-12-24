(in-package #:ntop.test)

(defstruct (%table-session (:constructor %make-table-session
                               (composition state config columns rows)))
  composition state config columns rows (clock 0d0))

(defun %table-session-states (session)
  (ntop.app.domain:app-state-widget-v-states (%table-session-state session)))

(defun %table-test-snapshot (count)
  (flet ((collect (function)
           (loop for index below count collect (funcall function index))))
    (ntop.app.domain:make-collection-snapshot
     :sampled-at 3d0
     :cpu-sample
     (ntop.cpu.domain:make-cpu-sample
      :sampled-at 3d0
      :core-values
      (collect (lambda (index)
                 (ntop.cpu.domain:make-cpu-core-value
                  :core-index index :usage-percent (float index 1d0)
                  :frequency-mhz 2000d0)))
      :average-usage-percent 5d0
      :load-average-1 0d0 :load-average-5 0d0 :load-average-15 0d0)
     :memory-sample
     (ntop.memory.domain:make-memory-sample
      :sampled-at 3d0
      :ram-used-bytes 1073741824 :ram-total-bytes 8589934592)
     :disk-sample
     (ntop.disk.domain:make-disk-sample
      :sampled-at 3d0
      :mounts
      (collect (lambda (index)
                 (ntop.disk.domain:make-disk-mount
                  :device-name (format nil "disk~2,'0D" index)
                  :mount-path (format nil "/m~2,'0D" (mod (* 7 index) 100))
                  :filesystem-type "apfs"
                  :used-bytes (* (1+ index) 1000000000)
                  :free-bytes (* (- 200 index) 1000000000)
                  :total-bytes (* (+ 201 index) 1000000000))))
      :devices nil)
     :temperature-sample
     (ntop.temperature.domain:make-temperature-sample
      :sampled-at 3d0
      :sensors
      (collect (lambda (index)
                 (ntop.temperature.domain:make-temperature-sensor
                  :name (format nil "sensor~2,'0D" index)
                  :temperature-celsius (float (+ 20 index) 1d0)))))
     :process-sample
     (ntop.process.domain:make-process-sample
      :sampled-at 3d0
      :signals
      (loop for (number name) in '((1 "HUP") (9 "KILL") (15 "TERM"))
            collect (ntop.process.domain:make-process-signal
                     :number number :name name))
      :processes
      (collect (lambda (index)
                 (ntop.process.domain:make-process-record
                  :pid (+ 100 index) :ppid 1
                  :name (format nil "proc~2,'0D" index)
                  :command (format nil "proc~2,'0D" index)
                  :resident-memory-bytes (* (1+ index) 1048576)
                  :ps-fallback-cpu-percent (float (- 90 index) 1d0))))))))

(defun %table-session-screen (session)
  (ntop.app.application::application-composition-screen
   (%table-session-composition session)))

(defun %table-session-areas (session)
  (ntop.app.application::application-composition-clickable-areas
   (%table-session-composition session)))

(defun %render-table-session (session &optional unix-time)
  (with-output-to-string (*standard-output*)
    (let ((composition (%table-session-composition session)))
      (funcall (ntop.app.application:application-composition-render composition)
               (%table-session-state session)
               (%table-session-config session)
               (ntop.app.application::%composition-current-snapshot composition)
               (%table-session-columns session)
               (%table-session-rows session)
               nil
               unix-time)))
  session)

(defun %table-session-collect (session count)
  (funcall (ntop.app.application:application-composition-on-snapshot
            (%table-session-composition session))
           (%table-test-snapshot count))
  (%render-table-session session))

(defun %table-session-focus (session widget)
  (setf (ntop.app.domain:app-state-selected-widget (%table-session-state session))
        (if (eq widget :cpu-legend) :cpu widget)
        (gethash :screen-selection-id (%table-session-states session)) widget)
  (%render-table-session session))

(defun %open-table-session (widget &key (count 40) (columns 160) (rows 48)
                                     basic-p (config (%wp12b-screen-config)))
  (let ((session
          (%make-table-session
           (ntop.app.application:make-application-composition config)
           (ntop.app.domain:make-app-state :basic-mode-p basic-p)
           config columns rows)))
    (when basic-p
      (setf (gethash :basic-table-selection (%table-session-states session))
            widget))
    (%table-session-collect session count)
    (%table-session-focus session widget)))

(defun %table-session-input (session input)
  (let ((state (%table-session-state session))
        (actions nil))
    (ntop.app.application:dispatch-application-input
     (ntop.app.application:make-application-keymap-state)
     input
     (ntop.app.application::%input-context-for-state
      state (%table-session-config session))
     (lambda (action) (push action actions))
     (constantly nil)
     :now (incf (%table-session-clock session) 2d0))
    (dolist (action (reverse actions))
      (funcall (ntop.app.application:application-composition-on-action
                (%table-session-composition session))
               state action))
    (%render-table-session session)))

(defun %table-session-press (session &rest keys)
  (dolist (key keys session)
    (%table-session-input
     session (ntop.ui:make-input-meaning :kind :key :key key))))

(defun %table-session-mouse (session gesture x y)
  (%table-session-input
   session
   (ntop.ui:make-input-meaning :kind :mouse :gesture gesture :x x :y y)))

(defun %table-session-widget-rectangle (session widget)
  (flet ((area-of (value)
           (find-if (lambda (area)
                      (and (eq (ntop.ui:clickable-area-action area) :screen-widget)
                           (eq (ntop.ui:clickable-area-value area) value)))
                    (%table-session-areas session))))
    (ntop.ui:clickable-area-rectangle
     (or (area-of widget)
         (and (eq widget :cpu-legend) (area-of :cpu))))))

(defun %table-session-areas-in (session widget action)
  (let* ((outer (%table-session-widget-rectangle session widget))
         (left (ntop.ui:rectangle-x outer))
         (top (ntop.ui:rectangle-y outer)))
    (remove-if-not
     (lambda (area)
       (let ((inner (ntop.ui:clickable-area-rectangle area)))
         (and (eq (ntop.ui:clickable-area-action area) action)
              (< (1- left) (ntop.ui:rectangle-x inner)
                 (+ left (ntop.ui:rectangle-width outer)))
              (< (1- top) (ntop.ui:rectangle-y inner)
                 (+ top (ntop.ui:rectangle-height outer))))))
     (%table-session-areas session))))

(defun %table-session-click (session widget action value)
  (let ((rectangle
          (ntop.ui:clickable-area-rectangle
           (find value (%table-session-areas-in session widget action)
                 :key #'ntop.ui:clickable-area-value))))
    (%table-session-mouse session "left-button-down"
                          (ntop.ui:rectangle-x rectangle)
                          (ntop.ui:rectangle-y rectangle))))

(defun %table-session-index (session widget)
  (let ((table-state
          (gethash (ecase widget
                     (:process :process)
                     (:cpu-legend :cpu)
                     (:disks :disk-table)
                     (:temperature :temperature-table))
                   (%table-session-states session))))
    (if table-state
        (ntop.ui:table-state-selected-index table-state)
        0)))

(defun %table-session-focus-id (session)
  (list (ntop.app.domain:app-state-selected-widget (%table-session-state session))
        (gethash :screen-selection-id (%table-session-states session))))

(defun %table-session-find-text (session widget text)
  (let* ((rectangle (%table-session-widget-rectangle session widget))
         (left (ntop.ui:rectangle-x rectangle))
         (top (ntop.ui:rectangle-y rectangle)))
    (loop for y from top below (+ top (ntop.ui:rectangle-height rectangle))
          for x = (search text
                          (cl-tty-kit:screen-row-string
                           (%table-session-screen session) y)
                          :start2 left
                          :end2 (+ left (ntop.ui:rectangle-width rectangle)))
          when x return (values x y))))

(defun %table-session-highlighted-p (session widget text)
  (multiple-value-bind (x y) (%table-session-find-text session widget text)
    (and x
         (equal (cl-tty-kit:cell-style
                 (cl-tty-kit:screen-cell (%table-session-screen session) x y))
                (ntop.ui:presentation-theme-style :default :selected-text)))))
