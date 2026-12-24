(in-package #:ntop.test)

(defun %linux-temperature-fixture-root (fixture)
  (asdf:system-relative-pathname "ntop"
                                 (format nil
                                         "t/platform/linux/fixtures/sysfs-device/~A/"
                                         fixture)))

(defun %collect-linux-temperature-fixture (fixture &optional collector)
  (let ((result nil)
        (active-collector
         (or collector
             (ntop.temperature.infrastructure:make-linux-temperature-collector
              (make-instance 'temperature-fixture-clock :time 10.0d0)))))
    (ntop.platform.linux:with-linux-root
     (%linux-temperature-fixture-root fixture)
     (ntop.shared.application:collect-temperature-sample active-collector
                                                         (lambda (sample)
                                                           (setf result (list
                                                                         :sample
                                                                         sample)))
                                                         (lambda (reason)
                                                           (setf result (list
                                                                         :unavailable
                                                                         reason)))))
    result))

(defun %collect-linux-temperature-without-root ()
  (let ((result nil)
        (collector
         (ntop.temperature.infrastructure:make-linux-temperature-collector
          (make-instance 'temperature-fixture-clock :time 10.0d0))))
    (let ((ntop.platform.linux:*linux-root* nil))
      (ntop.shared.application:collect-temperature-sample collector
                                                          (lambda (sample)
                                                            (setf result (list
                                                                          :sample
                                                                          sample)))
                                                          (lambda (reason)
                                                            (setf result (list
                                                                          :unavailable
                                                                          reason)))))
    result))

(defun %linux-temperature-sample-rows (sample)
  (mapcar
   (lambda (sensor)
     (list (ntop.temperature.domain:temperature-sensor-name sensor)
           (ntop.temperature.domain:temperature-sensor-temperature-celsius
            sensor)))
   (ntop.temperature.domain:temperature-sample-sensors sample)))

(cl-weave:describe "Linux temperature collector fixtures"
                   (cl-weave:it-each
                    (("complete"
                      (("coretemp: Package id 0" 42) ("coretemp" 0)
                       ("amdgpu: Edge" 58)))
                     ("thermal-only" (("acpitz" -5) ("x86_pkg_temp" 65))))
                    "collects ~A sensors at the collector boundary"
                    (fixture expected-rows)
                    (let* ((result (%collect-linux-temperature-fixture fixture))
                           (sample (second result)))
                      (cl-weave:expect (first result) :to-be :sample)
                      (cl-weave:expect (%linux-temperature-sample-rows sample)
                                       :to-equal
                                       expected-rows)
                      (cl-weave:expect
                       (ntop.shared.domain:sample-record-sampled-at sample)
                       :to-be
                       10.0d0)))
                   (cl-weave:it
                    "caches an empty source set until the 60-second refresh boundary"
                    (let* ((sampled-at 10.0d0)
                           (collector
                            (ntop.temperature.infrastructure:make-linux-temperature-collector
                             (make-instance 'temperature-fixture-clock
                                            :time
                                            sampled-at))))
                      (cl-weave:expect
                       (%collect-linux-temperature-fixture "empty" collector)
                       :to-equal
                       '(:unavailable :not-present))
                      (setf (%temperature-fixture-clock-time
                             (ntop.temperature.infrastructure::%temperature-clock
                              collector)) 69.0d0)
                      (cl-weave:expect
                       (%collect-linux-temperature-fixture "complete" collector)
                       :to-equal
                       '(:unavailable :not-present))
                      (setf (%temperature-fixture-clock-time
                             (ntop.temperature.infrastructure::%temperature-clock
                              collector)) 70.0d0)
                      (let* ((result
                              (%collect-linux-temperature-fixture "complete"
                                                                  collector))
                             (sample (second result)))
                        (cl-weave:expect (first result) :to-be :sample)
                        (cl-weave:expect (%linux-temperature-sample-rows sample)
                                         :to-equal
                                         '(("coretemp: Package id 0" 42)
                                           ("coretemp" 0)
                                           ("amdgpu: Edge" 58))))))
                   (cl-weave:it
                    "reports unsupported platform without a Linux root"
                    (cl-weave:expect (%collect-linux-temperature-without-root)
                                     :to-equal
                                     '(:unavailable :unsupported-platform)))
                   (cl-weave:it
                    "keeps malformed individual readings as nil values"
                    (let* ((result
                            (%collect-linux-temperature-fixture "malformed"))
                           (sample (second result)))
                      (cl-weave:expect (first result) :to-be :sample)
                      (cl-weave:expect (%linux-temperature-sample-rows sample)
                                       :to-equal
                                       '(("fixture-sensor" nil)))))
                   (cl-weave:it
                    "refreshes sources at 60 seconds and rereads values each sample"
                    (let* ((sampled-at 10.0d0)
                           (collector
                            (ntop.temperature.infrastructure:make-linux-temperature-collector
                             (make-instance 'temperature-fixture-clock
                                            :time
                                            sampled-at)))
                           (initial
                            (%collect-linux-temperature-fixture "complete"
                                                                collector)))
                      (cl-weave:expect (first initial) :to-be :sample)
                      (cl-weave:expect
                       (%linux-temperature-sample-rows (second initial))
                       :to-equal
                       '(("coretemp: Package id 0" 42) ("coretemp" 0)
                         ("amdgpu: Edge" 58)))
                      (setf (%temperature-fixture-clock-time
                             (ntop.temperature.infrastructure::%temperature-clock
                              collector)) 69.0d0)
                      (let ((cached
                             (%collect-linux-temperature-fixture "thermal-only"
                                                                 collector)))
                        (cl-weave:expect (first cached) :to-be :sample)
                        (cl-weave:expect
                         (%linux-temperature-sample-rows (second cached))
                         :to-equal
                         '(("coretemp: Package id 0" nil) ("coretemp" nil)
                           ("amdgpu: Edge" nil)))
                        (setf (%temperature-fixture-clock-time
                               (ntop.temperature.infrastructure::%temperature-clock
                                collector)) 70.0d0)
                        (let ((refreshed
                               (%collect-linux-temperature-fixture
                                "thermal-only"
                                collector)))
                          (cl-weave:expect (first refreshed) :to-be :sample)
                          (cl-weave:expect
                           (%linux-temperature-sample-rows (second refreshed))
                           :to-equal
                           '(("acpitz" -5) ("x86_pkg_temp" 65)))))))
                   (cl-weave:it "keeps an empty descriptor list empty"
                                (cl-weave:expect
                                 (ntop.temperature.infrastructure::%linux-temperature-sources
                                  nil)
                                 :to-be
                                 nil)
                                (cl-weave:expect
                                 (%collect-linux-temperature-fixture "empty")
                                 :to-equal
                                 '(:unavailable :not-present))))

(defun %linux-hwmon-files (number &rest entries)
  (loop for (name text) on entries by #'cddr
        collect (list (format nil "sys/class/hwmon/hwmon~D/~A" number name) text)))

(defun %linux-temperature-rows-in (root collector)
  (let ((rows nil))
    (ntop.platform.linux:with-linux-root root
      (ntop.shared.application:collect-temperature-sample
       collector
       (lambda (sample) (setf rows (%linux-temperature-sample-rows sample)))
       (lambda (reason) (setf rows reason))))
    rows))

(defun %make-linux-temperature-test-collector ()
  (ntop.temperature.infrastructure:make-linux-temperature-collector
   (make-instance 'temperature-fixture-clock :time 10.0d0)))

(cl-weave:describe
 "Linux temperature sensor device names"
 (cl-weave:it
  "names hwmon sensors after the device link or DRM card as btm does"
  (let ((links '(("hwmon0/device" . "../../../nvme0")
                 ("hwmon1/device" . "../../../nvme1")
                 ("hwmon2/device" . "../../../coretemp.0")
                 ("hwmon3/device" . "../../../0000:00:18.3")
                 ("hwmon4/device" . "../../../0000:03:00.0")
                 ("hwmon6/device" . "../../../nvme2"))))
    (%call-with-file-tree
     (append
      (%linux-hwmon-files 0 "name" "nvme" "temp1_input" "30000" "temp1_label" "composite")
      (%linux-hwmon-files 1 "name" "nvme" "temp1_input" "31000" "temp1_label" "Composite")
      (%linux-hwmon-files 2 "name" "coretemp" "temp1_input" "42000"
                          "temp1_label" "Package id 0")
      (%linux-hwmon-files 3 "name" "k10temp" "temp1_input" "43000")
      (%linux-hwmon-files 4 "name" "amdgpu" "temp1_input" "58000" "temp1_label" "edge"
                          "device/drm/card0/dev" "226:0")
      (%linux-hwmon-files 5 "name" "acpitz" "temp1_input" "20000")
      (%linux-hwmon-files 6 "temp1_input" "25000")
      (%linux-hwmon-files 7 "name" "xe" "temp1_input" "26000"
                          "device/drm/renderD128/dev" "226:128"))
     (lambda (root)
       (let ((ntop.platform.linux::*linux-readlink-function*
               (lambda (path)
                 (cdr (find-if (lambda (link)
                                 (uiop:string-suffix-p path (car link)))
                               links)))))
         (cl-weave:expect
          (mapcar #'first
                  (%linux-temperature-rows-in
                   root (%make-linux-temperature-test-collector)))
          :to-equal
          '("nvme0 (nvme): Composite" "nvme1 (nvme): Composite"
            "coretemp.0 (coretemp): Package id 0" "k10temp"
            "card0 (amdgpu): Edge" "acpitz" "nvme2" "xe")))))))

 (cl-weave:it
  "names a sensor by its own name when its device is not a link"
  (%call-with-file-tree
   (append
    (%linux-hwmon-files 0 "name" "k10temp" "temp1_input" "43000" "device/vendor" "0x1022")
    (%linux-hwmon-files 1 "name" "nvme" "temp1_input" "30000"))
   (lambda (root)
     (sb-posix:symlink "../../../nvme0"
                       (namestring (merge-pathnames "sys/class/hwmon/hwmon1/device" root)))
     (cl-weave:expect
      (mapcar #'first
              (%linux-temperature-rows-in root (%make-linux-temperature-test-collector)))
      :to-equal
      '("k10temp" "nvme0 (nvme)")))))

 (cl-weave:it
  "names a sensor by its own name when its device link is not UTF-8"
  (%call-with-file-tree
   (%linux-hwmon-files 0 "name" "nvme" "temp1_input" "30000")
   (lambda (root)
     (let ((link (namestring (merge-pathnames "sys/class/hwmon/hwmon0/device" root))))
       (cl-weave:expect
        (sb-alien:alien-funcall
         (sb-alien:extern-alien
          "symlink"
          (function sb-alien:int
                    (sb-alien:c-string :external-format :latin-1)
                    sb-alien:c-string))
         (format nil "nvme~C" (code-char 255))
         link)
        :to-equal 0)
       (unwind-protect
            (let ((sb-alien::*default-c-string-external-format* :utf-8))
              (cl-weave:expect
               (mapcar #'first
                       (%linux-temperature-rows-in
                        root (%make-linux-temperature-test-collector)))
               :to-equal '("nvme")))
         (sb-posix:unlink link))))))

 (cl-weave:it
  "reads device links from the file system by default"
  (%call-with-file-tree
   '(("plain" "text"))
   (lambda (root)
     (let ((link (namestring (merge-pathnames "device" root))))
       (sb-posix:symlink "../../../nvme0" link)
       (cl-weave:expect
        (list (funcall ntop.platform.linux::*linux-readlink-function* link)
              (funcall ntop.platform.linux::*linux-readlink-function*
                       (namestring (merge-pathnames "plain" root))))
        :to-equal
        '("../../../nvme0" nil)))))))

(cl-weave:describe
 "Linux temperature of suspended devices"
 (cl-weave:it
  "leaves a suspended device unread and reads it again once it is in D0"
  (%call-with-file-tree
   (append
    (%linux-hwmon-files 0 "name" "cold" "temp1_input" "40000" "device/power_state" "D3cold")
    (%linux-hwmon-files 1 "name" "on" "temp1_input" "41000" "device/power_state" "D0")
    (%linux-hwmon-files 2 "name" "odd" "temp1_input" "42000" "device/power_state" "unknown")
    (%linux-hwmon-files 3 "name" "plain" "temp1_input" "43000")
    (%linux-hwmon-files 4 "name" "blank" "temp1_input" "44000" "device/power_state" ""))
   (lambda (root)
     (let ((collector (%make-linux-temperature-test-collector)))
       (cl-weave:expect (%linux-temperature-rows-in root collector)
                        :to-equal
                        '(("cold" nil) ("on" 41) ("odd" 42) ("plain" 43) ("blank" nil)))
       (with-open-file (stream (merge-pathnames
                                "sys/class/hwmon/hwmon0/device/power_state" root)
                               :direction :output :if-exists :supersede)
         (write-line "D0" stream))
       (cl-weave:expect (first (%linux-temperature-rows-in root collector))
                        :to-equal
                        '("cold" 40)))))))
