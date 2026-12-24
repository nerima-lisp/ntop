(in-package #:ntop.test)

(defun %record-disk-history-tick (composition time bytes-by-device &rest mounts)
  (ntop.app.application::%record-disk-history
   composition
   (ntop.shared.domain:make-sample-record :sampled-at (float time 1d0))
   (ntop.disk.domain:make-disk-sample
    :sampled-at (float time 1d0)
    :mounts (apply #'%history-disk-mounts mounts)
    :devices (loop for (name bytes) in bytes-by-device
                   collect (ntop.disk.domain:make-disk-device
                            :device-name name
                            :read-bytes bytes
                            :write-bytes bytes)))))

(defun %record-disk-history-range (composition from to &rest mounts)
  (loop for time from from to to
        do (apply #'%record-disk-history-tick
                  composition time
                  (list (list "disk3" (* time 1048576))
                        (list "disk4" (* time 8388608)))
                  mounts)))

(defun %disk-history-graph-lines (composition)
  (let ((screen (cl-tty-kit:make-screen 129 41)))
    (ntop.ui:draw-widget
     :disk-io-graph screen
     (ntop.ui:make-rectangle :x 0 :y 0 :width 129 :height 41)
     nil
     (ntop.shared.application:make-application-config)
     (list :read (ntop.app.application::%history-series-for
                  composition :disk-io :read)
           :write (ntop.app.application::%history-series-for
                   composition :disk-io :write)))
    (loop for row below 41 collect (cl-tty-kit:screen-row-string screen row))))

(defun %disk-history-legend (composition)
  (loop for line in (%disk-history-graph-lines composition)
        for start = (search "/dev/" line)
        when start
          collect (subseq line start (position #\│ line :start start))))

(defun %disk-history-gap-columns (lines)
  (let* ((rows (subseq lines 8 25))
         (axis (position #\│ (first rows)))
         (drawn (loop for column from (1+ axis) below 129
                      unless (every (lambda (row) (char= (char row column) #\Space))
                                    rows)
                        collect column)))
    (loop for (left right) on drawn
          when (and right (> right (1+ left)))
            collect (- right left 1))))

(cl-weave:describe
  "application disk history"
  (cl-weave:it "graphs mounted volumes and follows them when their position changes"
    (let ((composition (%make-composition-test-instance)))
      (flet ((devices (bytes)
               (loop for name in '("disk0" "disk1" "disk2" "disk3")
                     collect (list name bytes)))
             (latest-rates (kind)
               (loop for series in (ntop.app.application::%history-series-for
                                    composition :disk-io kind)
                     for samples = (ntop.ui:chart-series-samples series)
                     for sample = (aref samples (1- (length samples)))
                     collect
                     (list (ntop.ui:chart-series-name series)
                           (ntop.shared.domain:history-sample-sampled-at sample)
                           (ntop.shared.domain:history-sample-value sample)))))
        (%record-disk-history-tick composition 10 (devices 100)
                                   '("devfs" nil "devfs")
                                   '("/dev/disk1s2" "disk1")
                                   '("/dev/disk3s5" "disk3"))
        (%record-disk-history-tick composition 11 (devices 150)
                                   '("/dev/disk3s5" "disk3"))
        (dolist (kind '(:read :write))
          (cl-weave:expect (latest-rates kind)
                           :to-equal
                           '(("/dev/disk1s2" 11d0 nil)
                             ("/dev/disk3s5" 11d0 50d0)))))))
  (cl-weave:it "marks only the missing one of two volumes with the same name"
    (let ((composition (%make-composition-test-instance))
          (mount '("/dev/disk3s5" "disk3")))
      (%record-disk-history-tick composition 0 '(("disk3" 0)) mount mount)
      (%record-disk-history-tick composition 1 '(("disk3" 10)) mount)
      (flet ((history (occurrence)
               (map 'list #'ntop.shared.domain:history-sample-value
                    (ntop.app.application::%history-samples-for
                     composition
                     (list :disk-io :read (list "/dev/disk3s5" occurrence))))))
        (cl-weave:expect (history 0) :to-equal '(0d0 10d0))
        (cl-weave:expect (history 1) :to-equal '(0d0 nil)))))
  (cl-weave:it "shows N/A for a removed volume until its last value leaves the window"
    (let ((composition (%make-composition-test-instance))
          (kept '("/dev/disk3s5" "disk3"))
          (removed '("/dev/disk4s1" "disk4"))
          (kept-legend '("/dev/disk3s5 R:   1.0MiB/s" "/dev/disk3s5 W:   1.0MiB/s")))
      (%record-disk-history-range composition 0 20 kept removed)
      (cl-weave:expect (%disk-history-legend composition)
                       :to-equal
                       (append kept-legend
                               '("/dev/disk4s1 R:   8.0MiB/s"
                                 "/dev/disk4s1 W:   8.0MiB/s")))
      (loop for (from to) in '((21 21) (22 80))
            do (%record-disk-history-range composition from to kept)
               (cl-weave:expect (%disk-history-legend composition)
                                :to-equal
                                (append kept-legend
                                        '("/dev/disk4s1 R:        N/A"
                                          "/dev/disk4s1 W:        N/A"))))
      (%record-disk-history-range composition 81 81 kept)
      (cl-weave:expect (%disk-history-legend composition) :to-equal kept-legend)))
  (cl-weave:it "breaks the line while a volume is missing"
    (let ((composition (%make-composition-test-instance))
          (kept '("/dev/disk3s5" "disk3"))
          (returning '("/dev/disk4s1" "disk4")))
      (%record-disk-history-range composition 0 20 kept returning)
      (%record-disk-history-range composition 21 40 kept)
      (%record-disk-history-range composition 41 60 kept returning)
      (cl-weave:expect (%disk-history-gap-columns
                        (%disk-history-graph-lines composition))
                       :to-equal '(40))
      (cl-weave:expect (last (%disk-history-legend composition) 2)
                       :to-equal
                       '("/dev/disk4s1 R:   8.0MiB/s"
                         "/dev/disk4s1 W:   8.0MiB/s")))))

(defun %disk-table-rates (composition snapshot)
  (loop for row in (ntop.app.presentation::%screen-disk-rows
                    (ntop.app.application::composition-view-disk-rows
                     (ntop.app.application::%composition-view composition))
                    snapshot)
        collect (list (getf row :read-rate) (getf row :write-rate))))

(defun %record-missing-disk-sample (composition time)
  (ntop.app.application::%record-disk-history
   composition
   (ntop.shared.domain:make-sample-record :sampled-at (float time 1d0))
   nil))

(cl-weave:describe
  "application disk history without a sample or device"
  (cl-weave:it "clears the last rates when the whole disk sample is unavailable"
    (let ((composition (%make-composition-test-instance))
          (mount '("/dev/disk4s1" "disk4"))
          (snapshot (ntop.app.domain:make-collection-snapshot :sampled-at 3d0)))
      (%record-disk-history-range composition 0 2 mount)
      (cl-weave:expect (%disk-table-rates composition snapshot)
                       :to-equal '((8388608d0 8388608d0)))
      (%record-missing-disk-sample composition 3)
      (cl-weave:expect (%disk-table-rates composition snapshot) :to-be-null)
      (cl-weave:expect (%disk-history-legend composition)
                       :to-equal '("/dev/disk4s1 R:        N/A"
                                   "/dev/disk4s1 W:        N/A"))
      (%record-disk-history-tick composition 5 '(("disk4" 41943040)) mount)
      (cl-weave:expect (%disk-table-rates composition snapshot)
                       :to-equal '((8388608d0 8388608d0)))))
  (cl-weave:it "keeps the frozen rows when a sample is unavailable while paused"
    (let ((composition (%make-composition-test-instance))
          (snapshot (ntop.app.domain:make-collection-snapshot :sampled-at 3d0)))
      (%record-disk-history-range composition 0 2 '("/dev/disk4s1" "disk4"))
      (funcall (ntop.app.application:application-composition-on-action composition)
               (ntop.app.domain:make-app-state :selected-widget :disks)
               (ntop.app.domain:make-app-action :kind :pause))
      (%record-missing-disk-sample composition 3)
      (cl-weave:expect (%disk-table-rates composition snapshot)
                       :to-equal '((8388608d0 8388608d0)))))
  (cl-weave:it "measures a returning device from its last known counters"
    (let ((composition (%make-composition-test-instance))
          (mount '("/dev/disk4s1" "disk4")))
      (flet ((rates-after (time devices &rest mounts)
               (apply #'%record-disk-history-tick composition time devices mounts)
               (%disk-table-rates composition nil)))
        (cl-weave:expect (rates-after 0 '(("disk4" 100)) mount) :to-equal '((0 0)))
        (cl-weave:expect (rates-after 1 '(("disk4" 200)) mount)
                         :to-equal '((100d0 100d0)))
        (cl-weave:expect (rates-after 2 nil mount) :to-equal '((nil nil)))
        (cl-weave:expect (rates-after 3 '(("disk3" 5))) :to-be-null)
        (cl-weave:expect (rates-after 5 '(("disk4" 1000)) mount)
                         :to-equal '((200d0 200d0)))
        (cl-weave:expect (rates-after 6 nil mount) :to-equal '((nil nil)))
        (cl-weave:expect (rates-after 7 '(("disk4" 10)) mount) :to-equal '((0 0)))
        (cl-weave:expect (rates-after 8 '(("disk4" 40)) mount)
                         :to-equal '((30d0 30d0)))))))
