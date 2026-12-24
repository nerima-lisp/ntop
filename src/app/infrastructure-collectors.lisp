(in-package #:ntop.app.infrastructure)

(defun make-platform-collectors (config clock process-command-p)
  (check-type config ntop.shared.application:application-config)
  (let ((enable-cache-memory-p
         (ntop.shared.application:application-config-enable-cache-memory-p
          config)))
    (append
     (list :cpu
           (ntop.cpu.infrastructure:make-cpu-collector :clock clock)
           :memory
           (ntop.memory.infrastructure:make-memory-collector :clock
                                                             clock
                                                             :enable-cache-memory-p
                                                             enable-cache-memory-p))
     (unless (ntop.shared.application:application-config-disable-gpu-p config)
       (list :gpu (ntop.gpu.infrastructure:make-gpu-collector clock config)))
     (list :network
           (ntop.network.infrastructure:make-network-collector clock)
           :disk
           (ntop.disk.infrastructure:make-disk-collector clock))
     #+darwin
     (list
      :temperature
      (ntop.temperature.infrastructure:make-darwin-temperature-collector clock))
     #+linux
     (list
      :temperature
      (ntop.temperature.infrastructure:make-linux-temperature-collector clock))
     (when (ntop.shared.application:application-config-battery-p config)
       (list :battery
             (ntop.battery.infrastructure:make-battery-collector clock)))
     (list :process
           (ntop.process.infrastructure:make-process-collector
            clock config :command-p process-command-p)))))

(defun %battery-absent-p (collector)
  "Return true only when COLLECTOR reports that the machine has no battery."
  (handler-case
      (ntop.shared.application:collect-battery-sample
       collector
       (constantly nil)
       (lambda (reason) (eq reason :not-present)))
    (error () nil)))

(defun %make-startup-battery-collector (clock)
  #+darwin
  (ignore-errors (ntop.platform.darwin:load-darwin-iohid-api))
  (ntop.battery.infrastructure:make-battery-collector clock))

(defun config-for-present-battery
    (config clock &key (make-collector #'%make-startup-battery-collector))
  "Return CONFIG, without the battery view when the machine has no battery.
A battery that cannot be read keeps its view, which then reports the failure."
  (if (and (ntop.shared.application:application-config-battery-p config)
           (%battery-absent-p (funcall make-collector clock)))
      (let ((copy (ntop.shared.application::copy-application-config config)))
        (setf (ntop.shared.application:application-config-battery-p copy) nil)
        copy)
      config))
