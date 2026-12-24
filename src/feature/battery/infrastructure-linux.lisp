(in-package #:ntop.battery.infrastructure)

(defun %linux-battery-charge-inputs (battery)
  (let ((energy-now (getf battery :energy-now-microwatt-hours))
        (energy-full (getf battery :energy-full-microwatt-hours))
        (charge-now (getf battery :charge-now-microamp-hours))
        (charge-full (getf battery :charge-full-microamp-hours))
        (capacity (getf battery :capacity-percent)))
    (cond
      ((numberp capacity)
       (values capacity 100))
      ((and (numberp energy-now) (numberp energy-full))
       (values energy-now energy-full))
      ((and (numberp charge-now) (numberp charge-full))
       (values charge-now charge-full))
      (t
       (values nil nil)))))

(defun %linux-battery-health-percent (battery)
  (let ((energy-full (getf battery :energy-full-microwatt-hours))
        (energy-design (getf battery :energy-full-design-microwatt-hours))
        (charge-full (getf battery :charge-full-microamp-hours))
        (charge-design (getf battery :charge-full-design-microamp-hours)))
    (cond
      ((and (numberp energy-full) (numberp energy-design))
       (ntop.battery.domain:battery-health-percent energy-full energy-design))
      ((and (numberp charge-full) (numberp charge-design))
       (ntop.battery.domain:battery-health-percent charge-full charge-design))
      (t
       nil))))

(defun %linux-battery-design-voltage (battery)
  "Microvolts that starship-battery multiplies charge and current by, or NIL."
  (loop for key in '(:voltage-max-design-microvolts :voltage-min-design-microvolts
                     :voltage-present-microvolts :voltage-now-microvolts)
        for value = (getf battery key)
        when (and value (> value 1))
          return value))

(defun %linux-battery-current-watts (battery)
  (let ((current (getf battery :current-now-microamps))
        (charge-full (find-if (lambda (value) (and value (> value 1)))
                              (list (getf battery :charge-full-microamp-hours)
                                    (getf battery :charge-full-design-microamp-hours))))
        (voltage (%linux-battery-design-voltage battery)))
    (cond
      ((null current) nil)
      ;; Without charge counters the driver reports current_now in microwatts.
      ((null charge-full) (/ current 1000000))
      (voltage (/ (* current voltage) 1000000000000)))))

(defun %linux-battery-power-watts (battery)
  (let* ((power (getf battery :power-now-microwatts))
         (watts (cond
                  ((and power (> power 10000)) (/ power 1000000))
                  ((getf battery :current-now-microamps)
                   (%linux-battery-current-watts battery))
                  (power 0))))
    (when watts
      (if (or (> watts 100) (< watts (/ 1 100000)))
          0
          watts))))

(defun %linux-battery-energy-watt-hours (battery)
  (let ((energy-now (getf battery :energy-now-microwatt-hours))
        (energy-full (getf battery :energy-full-microwatt-hours))
        (charge-now (getf battery :charge-now-microamp-hours))
        (charge-full (getf battery :charge-full-microamp-hours))
        (voltage (%linux-battery-design-voltage battery)))
    (cond
      ((and (numberp energy-now) (numberp energy-full))
       (values (/ energy-now 1000000)
               (/ energy-full 1000000)))
      ((and (numberp charge-now)
            (numberp charge-full)
            voltage)
       (values (/ (* charge-now voltage) 1000000000000)
               (/ (* charge-full voltage) 1000000000000)))
      (t
       (values nil nil)))))

(defun %linux-battery-device (battery)
  (multiple-value-bind (current maximum)
      (%linux-battery-charge-inputs battery)
    (let* ((charge-percent
             (when (and (numberp current) (numberp maximum))
               (ntop.battery.domain:battery-charge-percent current maximum)))
           (status (getf battery :status)))
      (unless (numberp charge-percent)
        (return-from %linux-battery-device (values nil :invalid-data)))
      (let* ((fully-charged-p
               (or (and (stringp status) (string-equal status "Full"))
                   (>= charge-percent 100)))
             (state
               (ntop.battery.domain:battery-state-from-signals (or status :unknown)
                nil
                (and (stringp status) (string-equal status "Charging"))
                charge-percent
                fully-charged-p))
             (power-watts (%linux-battery-power-watts battery))
             (health-percent (%linux-battery-health-percent battery))
             (seconds-to-full nil)
             (seconds-to-empty nil))
        (multiple-value-bind (energy-now energy-full)
            (%linux-battery-energy-watt-hours battery)
          (when (and (eq state :charging) energy-now energy-full)
            (let ((estimate
                    (ntop.battery.domain:battery-estimated-time-seconds (- energy-full energy-now)
                     power-watts)))
              (when (and estimate (<= estimate 36000))
                (setf seconds-to-full estimate))))
          (when (and (eq state :discharging) energy-now)
            (let ((estimate
                    (ntop.battery.domain:battery-estimated-time-seconds energy-now
                     power-watts)))
              (when (and estimate (<= estimate 864000))
                (setf seconds-to-empty estimate)))))
        (values
         (ntop.battery.domain:make-battery-device
          :name (getf battery :name)
          :charge-percent charge-percent
          :power-watts power-watts
          :state state
          :seconds-to-full seconds-to-full
          :seconds-to-empty seconds-to-empty
          :health-percent health-percent)
         nil)))))

(defun %linux-battery-devices (batteries)
  "Returns the measurable devices, or the first failure when none is measurable."
  (let ((devices nil)
        (failure nil))
    (dolist (battery batteries)
      (multiple-value-bind (device reason)
          (%linux-battery-device battery)
        (if reason
            (setf failure (or failure reason))
            (push device devices))))
    (if devices
        (values (nreverse devices) nil)
        (values nil failure))))

(defun %linux-battery-unavailable-reason (reason)
  (cond
   ((eq reason :root-unavailable) :unsupported-platform)
   ((typep reason 'ntop.shared.application:collector-unavailability-reason)
    reason)
   (t :read-failed)))

(defun read-linux-battery-devices (on-value on-unavailable)
  (ntop.platform.linux:read-linux-batteries
   (lambda (batteries)
     (if (null batteries)
         (funcall on-unavailable :not-present)
         (multiple-value-bind (devices reason)
             (%linux-battery-devices batteries)
           (if reason
               (funcall on-unavailable
                        (%linux-battery-unavailable-reason reason))
               (funcall on-value devices)))))
   (lambda (reason)
     (funcall on-unavailable
              (%linux-battery-unavailable-reason reason)))))

#+linux
(defmethod read-battery-devices
    ((collector battery-collector) on-value on-unavailable)
  (declare (ignore collector))
  (read-linux-battery-devices on-value on-unavailable))
