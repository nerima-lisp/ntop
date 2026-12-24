(in-package #:ntop.test)

(defun %apfs-container-test-statistics (&rest entries)
  (let ((statistics (make-hash-table :test #'equal)))
    (loop for (key value) on entries by #'cddr
          do (setf (gethash key statistics) value))
    statistics))

(cl-weave:describe
 "Darwin APFS container statistics"
 (cl-weave:it-run-if
  (member :darwin *features*)
  "gives an APFS volume the rates of its synthesized disk"
  (let ((values nil)
        (matched-classes nil)
        (search-options nil))
    (cl-weave:with-mocked-functions
     (((symbol-function 'ntop.platform.darwin:read-darwin-file-system-stats)
       (lambda (on-value on-unavailable)
         (declare (ignore on-unavailable))
         (funcall on-value
                  (list (%make-darwin-disk-test-statfs
                         "/dev/disk3s5" "/System/Volumes/Data" "apfs"
                         4096 100 40 10)))))
      ((symbol-function 'ntop.platform.darwin:read-darwin-volume-space-used)
       (lambda (mount-path on-value on-unavailable)
         (declare (ignore mount-path on-unavailable))
         (funcall on-value 300000)))
      ((symbol-function 'ntop.platform.darwin:read-darwin-block-storage-stats)
       (lambda (on-value on-unavailable)
         (declare (ignore on-unavailable))
         (funcall on-value
                  '((:device-name "disk0" :read-bytes 900 :write-bytes 800)))))
      ((symbol-function 'ntop.platform.darwin::call-with-iokit-services)
       (lambda (service-class on-service on-complete on-error)
         (declare (ignore on-error))
         (push service-class matched-classes)
         (funcall on-service 17)
         (funcall on-complete)))
      ((symbol-function 'ntop.platform.darwin::%darwin-iokit-device-name)
       (lambda (service)
         (declare (ignore service))
         "disk3"))
      ((symbol-function
        'ntop.platform.darwin::%io-registry-entry-search-cf-property)
       (lambda (service plane key allocator options)
         (declare (ignore service plane key allocator))
         (push options search-options)
         (sb-sys:int-sap 1)))
      ((symbol-function 'ntop.platform.darwin::%cf-release)
       (lambda (reference)
         (declare (ignore reference))
         nil))
      ((symbol-function 'ntop.platform.darwin::cf-value-to-lisp)
       (lambda (reference)
         (declare (ignore reference))
         (%apfs-container-test-statistics
          "Bytes (Read)" 700 "Bytes (Write)" 600))))
     (ntop.disk.infrastructure::read-disk-values
      (ntop.disk.infrastructure:make-disk-collector nil)
      (lambda (result) (setf values result))
      (lambda (reason) (error "Unexpected failure: ~S." reason))))
    (let* ((sample
             (ntop.disk.domain:make-disk-sample
              :sampled-at 1
              :mounts (getf values :mounts)
              :devices (getf values :devices)))
           (previous
             (ntop.disk.domain:make-disk-sample
              :sampled-at 0
              :mounts (getf values :mounts)
              :devices
              (list (ntop.disk.domain:make-disk-device
                     :device-name "disk3" :read-bytes 500 :write-bytes 590))))
           (row (first (ntop.disk.domain:disk-sample-rows previous sample))))
      (cl-weave:expect matched-classes :to-equal '("AppleAPFSMedia"))
      (cl-weave:expect search-options :to-equal '(3))
      (cl-weave:expect (getf row :read-rate) :to-equal 200)
      (cl-weave:expect (getf row :write-rate) :to-equal 10))))
 (cl-weave:it-each
  ((("Bytes (Read)" 7 "Bytes (Write)" 6)
    (:device-name "disk3" :read-bytes 7 :write-bytes 6))
   (("Bytes (Read)" 0 "Bytes (Write)" 0)
    (:device-name "disk3" :read-bytes 0 :write-bytes 0))
   (("Bytes (Read)" 7) nil)
   (("Bytes (Write)" 6) nil)
   (("Bytes (Read)" -1 "Bytes (Write)" 6) nil)
   (("Bytes (Read)" 7 "Bytes (Write)" "6") nil)
   (("Bytes (Read)" 7 "Bytes (Write)" 6 "Latency Time (Read)" 0) nil))
  "reads container counters from ~S"
  (entries expected)
  (cl-weave:expect
   (ntop.disk.infrastructure::%darwin-container-device-row
    "disk3" (apply #'%apfs-container-test-statistics entries))
   :to-equal expected))
 (cl-weave:it "rejects container statistics that are not a dictionary"
  (cl-weave:expect
   (ntop.disk.infrastructure::%darwin-container-device-row "disk3" nil)
   :to-be-null))
 (cl-weave:it-each
  (((:value ("disk0")) ("disk3" "disk1") (:value ("disk0" "disk3" "disk1")))
   ((:value ("disk0")) nil (:value ("disk0")))
   ((:unavailable :permission-denied) ("disk3" "disk1")
    (:value ("disk3" "disk1")))
   ((:unavailable :permission-denied) nil (:unavailable :permission-denied)))
  "combines physical result ~S with containers ~S"
  (physical containers expected)
  (let ((result nil))
    (flet ((rows (names)
             (mapcar (lambda (name) (list :device-name name)) names)))
      (ntop.disk.infrastructure::%read-darwin-storage-stats
       (lambda (on-value on-unavailable)
         (if (eq (first physical) :value)
             (funcall on-value (rows (second physical)))
             (funcall on-unavailable (second physical))))
       (lambda () (rows containers))
       (lambda (rows)
         (setf result
               (list :value
                     (mapcar (lambda (row) (getf row :device-name)) rows))))
       (lambda (reason) (setf result (list :unavailable reason)))))
    (cl-weave:expect result :to-equal expected)))
 (cl-weave:it-run-if
  (member :darwin *features*)
  "keeps other containers when one cannot be read"
  (let ((rows nil))
    (cl-weave:with-mocked-functions
     (((symbol-function 'ntop.platform.darwin::call-with-iokit-services)
       (lambda (service-class on-service on-complete on-error)
         (declare (ignore service-class on-error))
         (funcall on-service 1)
         (funcall on-service 3)
         (funcall on-complete)))
      ((symbol-function 'ntop.platform.darwin::%darwin-iokit-device-name)
       (lambda (service)
         (if (= service 1) (error "Unreadable name.") "disk3")))
      ((symbol-function
        'ntop.disk.infrastructure::%read-darwin-container-statistics)
       (lambda (service)
         (declare (ignore service))
         (%apfs-container-test-statistics
          "Bytes (Read)" 7 "Bytes (Write)" 6))))
     (setf rows (ntop.disk.infrastructure::%read-darwin-container-rows)))
    (cl-weave:expect
     rows :to-equal
     '((:device-name "disk3" :read-bytes 7 :write-bytes 6))))))
