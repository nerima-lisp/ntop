(in-package #:ntop.app.application)

  (defun %gpu-readings (snapshot styles)
    (let* ((sample
            (and snapshot
                 (ntop.app.domain:collection-snapshot-gpu-sample snapshot)))
           (devices (and sample (ntop.gpu.domain:gpu-sample-devices sample))))
      ;; SBCL signals an internal TYPE-ERROR inlining this call when a slot type is empty.
      (declare (notinline ntop.ui:make-gpu-reading))
      (loop for device in devices
            for position from 0
            collect
            (ntop.ui:make-gpu-reading
             :label (ntop.gpu.domain:gpu-display-name
                     nil position (length devices) t)
             :usage-percent (ntop.gpu.domain:gpu-device-usage-percent device)
             :memory-used-bytes
             (ntop.gpu.domain:gpu-device-memory-used-bytes device)
             :memory-capacity-bytes
             (and (ntop.gpu.domain:gpu-device-memory-total-capacity-p device)
                  (ntop.gpu.domain:gpu-device-memory-total-bytes device))
             :style (cdr (assoc (%gpu-history-id device position)
                                styles
                                :test (function equal)))))))
  (defun %gpu-memory-series-data (composition &optional snapshot)
    (let* ((colors
            (ntop.ui:presentation-theme-style
             (string-downcase
              (string
               (ntop.shared.application:application-config-theme
                (application-composition-config composition))))
             :gpu-colors))
           (view (%composition-view composition))
           (device-totals (composition-view-gpu-memory-device-totals view))
           (series nil)
           (styles nil)
           (total-bytes 0))
      (loop for key across (composition-view-history-keys view)
            when (and (eq (first key) :gpu-memory) (eq (second key) :used))
              do (let ((samples (%history-samples-for composition key))
                       (style (and colors
                                   (nth (mod (length series) (length colors))
                                        colors))))
                   (when (plusp (length samples))
                     (push (ntop.ui:make-chart-series
                            :name (gethash key
                                           (application-composition-history-names
                                            composition))
                            :style style
                            :samples samples)
                           series)
                     (push (cons (third key) style) styles)
                     (incf total-bytes (gethash (third key) device-totals)))))
      (let ((readings (%gpu-readings snapshot styles)))
        (when (or (null snapshot)
                  (some (function ntop.ui:gpu-reading-available-p) readings))
          (append
           (when series
             (list :gpu-memory-series (nreverse series)
                   :gpu-memory-total-bytes total-bytes))
           (when readings
             (list :gpu-readings readings)))))))
  (defun %gpu-history-id (device position)
    (list (ntop.gpu.domain:gpu-device-name device) position))
  (defun %record-gpu-history (composition record sample)
    (when sample
      (loop for device in (ntop.gpu.domain:gpu-sample-devices sample)
            for position from 0
            for id = (%gpu-history-id device position)
            for name = (or (first id) (format nil "GPU~D" position))
            for used = (ntop.gpu.domain:gpu-device-memory-used-bytes device)
            for total = (ntop.gpu.domain:gpu-device-memory-total-bytes device)
            for memory-percent = (ntop.gpu.domain:gpu-memory-percent used total)
            do (progn
                 (%append-composition-history
                  composition
                  (list :gpu :usage id)
                  name
                  record
                  (ntop.gpu.domain:gpu-device-usage-percent device))
                 (%append-composition-history
                  composition
                  (list :gpu :memory id)
                  name
                  record
                  memory-percent)
                 (%append-composition-history
                  composition
                  (list :gpu-memory :used id)
                  name
                  record
                  (and memory-percent used))
                 (when memory-percent
                   (setf (gethash
                          id
                          (application-composition-gpu-memory-device-totals
                           composition))
                         total))))))
