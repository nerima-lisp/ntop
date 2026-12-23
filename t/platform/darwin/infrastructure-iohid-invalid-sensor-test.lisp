(in-package #:ntop.test)

(declaim (notinline %opaque-double-float))
(defun %opaque-double-float (high low)
  (sb-kernel:make-double-float high low))

(cl-weave:describe
  "IOHID invalid sensor"
  (cl-weave:it-run-if
    (member :darwin *features*)
    "reads quiet, negative and signalling NaN as no temperature"
    (let ((value 0d0)
          (handle
            (ntop.platform.darwin::%make-darwin-iohid-service-handle
             (sb-sys:int-sap 90) 90)))
      (with-iohid-mocked-functions
       (((symbol-function
          'ntop.platform.darwin::%iohid-service-client-copy-event)
         (lambda (service type options timestamp)
           (declare (ignore service type options timestamp))
           (sb-sys:int-sap 91)))
        ((symbol-function 'ntop.platform.darwin::%iohid-event-get-float-value)
         (lambda (event field)
           (declare (ignore event field))
           value))
        ((symbol-function 'ntop.platform.darwin::%cf-release)
         (lambda (reference)
           (declare (ignore reference)))))
       (dolist (nan (list (%opaque-double-float #x7ff80000 0)
                          (%opaque-double-float -524288 0)
                          (%opaque-double-float #x7ff00000 1)))
         (setf value nan)
         (cl-weave:expect
          (ntop.platform.darwin::%read-darwin-iohid-service-temperature handle)
          :to-be-null)))))
  (cl-weave:it-run-if
    (member :darwin *features*)
    "keeps the other sensor temperatures when one sensor reports NaN"
    (let* ((readings
             (list (cons 92 42.5d0)
                   (cons 93 (%opaque-double-float #x7ff80000 0))
                   (cons 94 31.0d0)))
           (services
             (loop for name in '("Die" "Broken" "Palm")
                   for (address) in readings
                   collect (list address
                                 name
                                 (ntop.platform.darwin::%make-darwin-iohid-service-handle
                                  (sb-sys:int-sap address) address))))
           (collector
             (ntop.temperature.infrastructure:make-darwin-temperature-collector
              (make-instance 'temperature-fixture-clock :time 0.0d0)
              :api-loader
              (lambda ()
                (list :enumerate-services (lambda () services)
                      :read-temperature
                      #'ntop.platform.darwin::%read-darwin-iohid-service-temperature)))))
      (with-iohid-mocked-functions
       (((symbol-function
          'ntop.platform.darwin::%iohid-service-client-copy-event)
         (lambda (service type options timestamp)
           (declare (ignore type options timestamp))
           service))
        ((symbol-function 'ntop.platform.darwin::%iohid-event-get-float-value)
         (lambda (event field)
           (declare (ignore field))
           (cdr (assoc (sb-sys:sap-int event) readings))))
        ((symbol-function 'ntop.platform.darwin::%cf-release)
         (lambda (reference)
           (declare (ignore reference)))))
       (let ((result (%collect-darwin-temperature-sample collector)))
         (cl-weave:expect (first result) :to-be :sample)
         (cl-weave:expect (%darwin-temperature-rows (second result))
                          :to-equal
                          '(("Die" 42.5d0) ("Broken" nil) ("Palm" 31.0d0))))))))
