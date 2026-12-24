(in-package #:ntop.test)

(defun capture-linux-disk-values ()
  (let ((result nil)
        (reason nil))
    (ntop.disk.infrastructure::read-linux-disk-values
     (lambda (values)
       (setf result values))
     (lambda (unavailable)
       (setf reason unavailable)))
    (values result reason)))

(cl-weave:describe "Linux disk availability"
                   (cl-weave:it
                    "reports no device with the shared not-present reason"
                    (let ((result nil)
                          (reason nil))
                      (cl-weave:with-mocked-functions
                       (((symbol-function 'ntop.platform.linux:read-proc-mounts)
                         (lambda (on-value on-unavailable)
                           (declare (ignore on-unavailable))
                           (funcall on-value nil)))
                        ((symbol-function
                          'ntop.platform.linux:read-proc-diskstats)
                         (lambda (on-value on-unavailable)
                           (declare (ignore on-unavailable))
                           (funcall on-value nil))))
                       (ntop.disk.infrastructure::read-linux-disk-values
                        (lambda (values)
                          (setf result values))
                        (lambda (unavailable)
                          (setf reason unavailable))))
                      (cl-weave:expect result :to-be-null)
                      (cl-weave:expect reason :to-be :not-present))))

(cl-weave:describe "Linux disk reader error classification"
                   (cl-weave:it
                    "preserves diskstats failure when both inventories are empty"
                    (let ((value :unset)
                          (reason nil))
                      (ntop.platform.linux:with-linux-root
                       #p"t/feature/disk/fixtures/linux/mixed/"
                       (cl-weave:with-mocked-functions
                        (((symbol-function
                           'ntop.platform.linux:read-proc-mounts)
                          (lambda (on-value on-unavailable)
                            (declare (ignore on-unavailable))
                            (funcall on-value nil)))
                         ((symbol-function
                           'ntop.platform.linux:read-proc-diskstats)
                          (lambda (on-value on-unavailable)
                            (declare (ignore on-value))
                            (funcall on-unavailable :permission-denied))))
                        (ntop.disk.infrastructure::read-linux-disk-values
                         (lambda (result)
                           (setf value result))
                         (lambda (unavailable)
                           (setf reason unavailable))))
                       (cl-weave:expect value :to-be :unset)
                       (cl-weave:expect reason :to-be :permission-denied)))))

(cl-weave:describe
 "Linux disk values"
 (cl-weave:it-each
  (("mixed mount rows" #p"t/feature/disk/fixtures/linux/mixed/"
                       2
                       2
                       nil
                       2
                       "/dev/sda\\p1"
                       "sda\\p1"
                       81920
                       12288
                       69632
                       2560
                       5120
                       "mnt/fail")
   ("missing diskstats" #p"t/feature/disk/fixtures/linux/missing-diskstats/"
                        1
                        0
                        nil
                        1
                        "/dev/loop0"
                        "loop0"
                        81920
                        12288
                        69632
                        nil
                        nil
                        nil)
   ("unsupported filesystem" #p"t/feature/disk/fixtures/linux/unsupported/"
                             0
                             1
                             nil
                             0
                             nil
                             "sda1"
                             nil
                             nil
                             nil
                             2560
                             5120
                             nil)
   ("malformed mount row" #p"t/feature/disk/fixtures/linux/malformed/"
                          0
                          1
                          nil
                          0
                          nil
                          "sda1"
                          nil
                          nil
                          nil
                          2560
                          5120
                          nil)
   ("missing mounts" #p"t/feature/disk/fixtures/linux/missing-mounts/"
                     0
                     0
                     :read-failed
                     0
                     nil
                     nil
                     nil
                     nil
                     nil
                     nil
                     nil
                     nil))
  "assembles the ~A fixture"
  (case-id fixture
           expected-mount-count
           expected-device-count
           expected-reason
           expected-statvfs-count
           expected-mount-device
           expected-io-key
           expected-total
           expected-free
           expected-used
           expected-read
           expected-write
           failed-path)
  (let* ((statvfs-paths nil)
         (ntop.platform.linux::*linux-statvfs-function*
          (lambda (pathname)
           (let ((path (namestring pathname)))
            (push path statvfs-paths)
            (unless (and failed-path (search failed-path path))
             '(:block-size 4096
                           :fragment-size
                           4096
                           :blocks
                           20
                           :free-blocks
                           5
                           :available-blocks
                           3
                           :files
                           1
                           :free-files
                           0
                           :available-files
                           0
                           :name-max
                           255))))))
   (ntop.platform.linux:with-linux-root fixture
                                        (multiple-value-bind (result reason)
                                          (capture-linux-disk-values)
                                         (cl-weave:expect reason
                                                          :to-be
                                                          expected-reason)
                                         (cl-weave:expect (length statvfs-paths)
                                                          :to-be
                                                          expected-statvfs-count)
                                         (if expected-reason
                                           (cl-weave:expect result :to-be nil)
                                           (let ((mounts (getf result :mounts))
                                                 (devices
                                                  (getf result :devices)))
                                            (cl-weave:expect (length mounts)
                                                             :to-be
                                                             expected-mount-count)
                                            (cl-weave:expect (length devices)
                                                             :to-be
                                                             expected-device-count)
                                            (when expected-mount-device
                                             (let ((mount (first mounts)))
                                              (cl-weave:expect
                                               (ntop.disk.domain:disk-mount-device-name
                                                mount)
                                               :to-equal
                                               expected-mount-device)
                                              (cl-weave:expect
                                               (ntop.disk.domain:disk-mount-filesystem-type
                                                mount)
                                               :to-equal
                                               "ext4")
                                              (progn
                                               (cl-weave:expect
                                                (ntop.disk.domain:disk-mount-io-key
                                                 mount)
                                                :to-equal
                                                expected-io-key)
                                               (when failed-path
                                                (cl-weave:expect
                                                 (position #\\
                                                           (ntop.disk.domain:disk-mount-io-key
                                                            mount))
                                                 :to-be
                                                 3)))
                                              (cl-weave:expect
                                               (ntop.disk.domain:disk-mount-total-bytes
                                                mount)
                                               :to-be
                                               expected-total)
                                              (cl-weave:expect
                                               (ntop.disk.domain:disk-mount-free-bytes
                                                mount)
                                               :to-be
                                               expected-free)
                                              (cl-weave:expect
                                               (ntop.disk.domain:disk-mount-used-bytes
                                                mount)
                                               :to-be
                                               expected-used))
                                             (when failed-path
                                              (let ((mount
                                                     (find "/mnt/fail"
                                                           mounts
                                                           :key
                                                           #'ntop.disk.domain:disk-mount-mount-path
                                                           :test
                                                           #'string=)))
                                               (cl-weave:expect mount
                                                                :to-be-truthy)
                                               (when mount
                                                (cl-weave:expect
                                                 (ntop.disk.domain:disk-mount-device-name
                                                  mount)
                                                 :to-equal
                                                 "/dev/sdb1")
                                                (cl-weave:expect
                                                 (ntop.disk.domain:disk-mount-mount-path
                                                  mount)
                                                 :to-equal
                                                 "/mnt/fail")
                                                (cl-weave:expect
                                                 (ntop.disk.domain:disk-mount-filesystem-type
                                                  mount)
                                                 :to-equal
                                                 "ext4")
                                                (cl-weave:expect
                                                 (ntop.disk.domain:disk-mount-io-key
                                                  mount)
                                                 :to-equal
                                                 "sdb1")
                                                (cl-weave:expect
                                                 (ntop.disk.domain:disk-mount-total-bytes
                                                  mount)
                                                 :to-be
                                                 nil)
                                                (cl-weave:expect
                                                 (ntop.disk.domain:disk-mount-free-bytes
                                                  mount)
                                                 :to-be
                                                 nil)
                                                (cl-weave:expect
                                                 (ntop.disk.domain:disk-mount-used-bytes
                                                  mount)
                                                 :to-be
                                                 nil)))))
                                            (when expected-read
                                             (let ((device (first devices)))
                                              (cl-weave:expect
                                               (ntop.disk.domain:disk-device-device-name
                                                device)
                                               :to-equal
                                               expected-io-key)
                                              (cl-weave:expect
                                               (ntop.disk.domain:disk-device-read-bytes
                                                device)
                                               :to-be
                                               expected-read)
                                              (cl-weave:expect
                                               (ntop.disk.domain:disk-device-write-bytes
                                                device)
                                               :to-be
                                               expected-write))))))))))

(defun %linux-disk-mapper-sample (sampled-at read-sectors)
  (cl-weave:with-mocked-functions
   (((symbol-function 'ntop.platform.linux:read-proc-diskstats)
     (lambda (on-value on-unavailable)
       (ntop.platform.linux::parse-proc-diskstats
        (format nil "253 0 dm-0 10 0 ~D 0 10 0 200 0 0 0 0~%" read-sectors)
        on-value
        on-unavailable))))
   (let ((values (capture-linux-disk-values)))
     (ntop.disk.domain:make-disk-sample :sampled-at sampled-at
                                        :mounts (getf values :mounts)
                                        :devices (getf values :devices)))))

(cl-weave:describe
 "Linux disk rates behind device symlinks"
 (cl-weave:it
  "reports the rate of a mapper volume from its dm device"
  (let ((ntop.platform.linux::*linux-readlink-function*
         (lambda (path)
           (and (uiop:string-suffix-p path "dev/mapper/cryptroot") "../dm-0"))))
    (ntop.platform.linux:with-linux-root
     #p"t/feature/disk/fixtures/linux/mapper/"
     (let ((row (first (ntop.disk.domain:disk-sample-rows
                        (%linux-disk-mapper-sample 10d0 100)
                        (%linux-disk-mapper-sample 12d0 300)))))
       (cl-weave:expect (getf row :read-rate) :to-equal 51200d0)
       (cl-weave:expect (getf row :disk) :to-equal "/dev/dm-0")
       (cl-weave:expect (getf row :io-key) :to-equal "dm-0"))))))

(defun %linux-disk-link-mount (device links)
  (let* ((root "t/feature/disk/fixtures/linux/mapper/")
         (queried nil)
         (ntop.platform.linux::*linux-readlink-function*
          (lambda (path)
            (push path queried)
            (cdr (assoc (subseq path (length root)) links :test #'string=)))))
    (ntop.platform.linux:with-linux-root
     (pathname root)
     (let ((mount (ntop.disk.infrastructure::linux-disk-mount-from-entry
                   (list :device device :mount-point "/" :type "ext4"))))
       (values (ntop.disk.domain:disk-mount-device-name mount)
               (ntop.disk.domain:disk-mount-io-key mount)
               (nreverse queried))))))

(defun %linux-disk-link-chain (length)
  (loop for index below length
        collect (cons (format nil "dev/link~D" index)
                      (format nil "link~D" (1+ index)))))

(cl-weave:describe
 "Linux disk device symlink resolution"
 (cl-weave:it-each
  (("/dev/mapper/cryptroot" (("dev/mapper/cryptroot" . "../dm-0")) "/dev/dm-0" "dm-0")
   ("/dev/vg0/root" (("dev/vg0/root" . "../dm-1")) "/dev/dm-1" "dm-1")
   ("/dev/mapper/abs" (("dev/mapper/abs" . "/dev/dm-2")) "/dev/dm-2" "dm-2")
   ("/dev/disk/by-uuid/1234" (("dev/disk/by-uuid/1234" . "../../sda2")) "/dev/sda2" "sda2")
   ("/dev/mapper/sda" (("dev/mapper/sda" . "../dm-3")) "/dev/dm-3" "dm-3")
   ("/dev/mapper/up" (("dev/mapper/up" . "../../../.././dm-4")) "/dm-4" "dm-4")
   ("/dev/root" nil "/dev/root" "root")
   ("/dev/sda1" nil "/dev/sda1" "sda1")
   ("/dev/mapper/loop" (("dev/mapper/loop" . "loop")) "/dev/mapper/loop" "loop"))
  "resolves ~A"
  (device links expected-name expected-io-key)
  (multiple-value-bind (name io-key)
      (%linux-disk-link-mount device links)
    (cl-weave:expect name :to-equal expected-name)
    (cl-weave:expect io-key :to-equal expected-io-key)))
 (cl-weave:it
  "keeps a source without a leading slash whole and never reads it as a link"
  (multiple-value-bind (name io-key queried)
      (%linux-disk-link-mount "tank/sda" nil)
    (cl-weave:expect name :to-equal "tank/sda")
    (cl-weave:expect io-key :to-equal "tank/sda")
    (cl-weave:expect queried :to-be-null)))
 (cl-weave:it
  "follows at most eight links"
  (cl-weave:expect (%linux-disk-link-mount "/dev/link0" (%linux-disk-link-chain 8))
                   :to-equal "/dev/link8")
  (cl-weave:expect (%linux-disk-link-mount "/dev/link0" (%linux-disk-link-chain 9))
                   :to-equal "/dev/link0"))
 (cl-weave:it
  "keeps the mounted name when the link cannot be read"
  (let ((ntop.platform.linux::*linux-readlink-function* #'sb-posix:readlink))
    (ntop.platform.linux:with-linux-root
     #p"t/feature/disk/fixtures/linux/mapper/"
     (cl-weave:expect
      (ntop.platform.linux::resolve-linux-device-path "/dev/mapper/cryptroot")
      :to-equal "/dev/mapper/cryptroot"))))
 (cl-weave:it
  "keeps the mounted name without a root or a link reader"
  (let ((ntop.platform.linux::*linux-readlink-function* (lambda (path) path))
        (ntop.platform.linux:*linux-root* nil))
    (cl-weave:expect (ntop.platform.linux::resolve-linux-device-path "/dev/x")
                     :to-equal "/dev/x"))
  (let ((ntop.platform.linux::*linux-readlink-function* nil))
    (ntop.platform.linux:with-linux-root
     #p"t/feature/disk/fixtures/linux/mapper/"
     (cl-weave:expect (ntop.platform.linux::resolve-linux-device-path "/dev/x")
                      :to-equal "/dev/x")))))

(cl-weave:describe
 "Linux disk device symlink with undecodable bytes"
 (cl-weave:it
  "keeps the mounted name when the link target is not UTF-8"
  (host-kit:call-with-temporary-directory
   (lambda (directory)
     (let ((link (concatenate 'string (sb-ext:native-namestring directory) "volume")))
       (cl-weave:expect
        (sb-alien:alien-funcall
         (sb-alien:extern-alien
          "symlink"
          (function sb-alien:int
                    (sb-alien:c-string :external-format :latin-1)
                    sb-alien:c-string))
         (format nil "dm-~C" (code-char 255))
         link)
        :to-equal 0)
       (let ((ntop.platform.linux::*linux-readlink-function* #'sb-posix:readlink)
             (sb-alien::*default-c-string-external-format* :utf-8))
         (ntop.platform.linux:with-linux-root
          directory
          (cl-weave:expect
           (ntop.platform.linux::resolve-linux-device-path "/volume")
           :to-equal "/volume")))))
   :prefix "ntop-linux-link-test-")))
