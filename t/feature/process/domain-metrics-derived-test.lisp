(in-package #:ntop.test)

(cl-weave:describe "WP4 process metrics"
                   (cl-weave:around-each (next)
                                         (let ((cl-weave:*property-seed*
                                                20261024))
                                           (funcall next)))
                   (cl-weave:it-property
                    "WP4 process read rate follows fractional elapsed time"
                    ((values
                      (cl-weave:gen-tuple
                       (cl-weave:gen-integer :min 0 :max 1000000)
                       (cl-weave:gen-integer :min 0 :max 1000000)
                       (cl-weave:gen-integer :min 1 :max 60))))
                    (destructuring-bind (previous increment elapsed) values
                      (let* ((before
                              (%wp4-metrics-record 81 :read-bytes previous))
                             (after
                              (%wp4-metrics-record 81
                                                   :read-bytes
                                                   (+ previous increment)))
                             (actual
                              (%wp4-read-bytes-per-second
                               (%wp4-metrics-sample 0 before)
                               (%wp4-metrics-sample elapsed after)
                               81)))
                        (cl-weave:expect actual
                                         :to-equal
                                         (values (floor increment elapsed))))))
                   (cl-weave:it-property
                    "WP4 reset read counters never produce negative rates"
                    ((values
                      (cl-weave:gen-tuple
                       (cl-weave:gen-integer :min 0 :max 1000000)
                       (cl-weave:gen-integer :min 0 :max 1000000)
                       (cl-weave:gen-integer :min 1 :max 60))))
                    (destructuring-bind (previous current elapsed) values
                      (let ((actual
                             (%wp4-read-bytes-per-second
                              (%wp4-metrics-sample 0
                                                   (%wp4-metrics-record 91
                                                                        :read-bytes
                                                                        previous))
                              (%wp4-metrics-sample elapsed
                                                   (%wp4-metrics-record 91
                                                                        :read-bytes
                                                                        current))
                              91)))
                        (cl-weave:expect actual
                                         :to-satisfy
                                         (lambda (rate)
                                           (>= rate 0))))))
                   (cl-weave:it
                    "returns no current-usage percentage without system activity data"
                    (let* ((previous
                            (%wp4-metrics-sample 0
                                                 (%wp4-metrics-record 101
                                                                      :cpu-time-ns
                                                                      0)))
                           (current
                            (%wp4-metrics-sample 1
                                                 (%wp4-metrics-record 101
                                                                      :cpu-time-ns
                                                                      1000000000))))
                      (cl-weave:expect
                       (ntop.process.domain::process-cpu-percent previous
                                                                 current
                                                                 101
                                                                 4
                                                                 :current-usage-p
                                                                 t)
                       :to-be
                       nil)))
                   (cl-weave:it "rejects unsupported CPU accounting modes"
                                (let* ((previous
                                        (%wp4-metrics-sample 0
                                                             (%wp4-metrics-record
                                                              102
                                                              :cpu-time-ns
                                                              0)))
                                       (current
                                        (%wp4-metrics-sample 1
                                                             (%wp4-metrics-record
                                                              102
                                                              :cpu-time-ns
                                                              1000000000))))
                                  (cl-weave:expect
                                   (handler-case (progn
                                                   (ntop.process.domain::process-cpu-percent
                                                    previous
                                                    current
                                                    102
                                                    2
                                                    :cpu-mode
                                                    :unsupported)
                                                   :returned)
                                     (error ()
                                       :signaled))
                                   :to-be
                                   :signaled)))
                   (cl-weave:it
                    "leaves normalized CPU unavailable when capacity is zero"
                    (let* ((previous
                            (%wp4-metrics-sample 0
                                                 (%wp4-metrics-record 103
                                                                      :cpu-time-ns
                                                                      0)))
                           (current
                            (%wp4-metrics-sample 1
                                                 (%wp4-metrics-record 103
                                                                      :cpu-time-ns
                                                                      1000000000))))
                      (cl-weave:expect
                       (ntop.process.domain::process-cpu-percent previous
                                                                 current
                                                                 103
                                                                 0)
                       :to-be
                       nil)))
                   (cl-weave:it
                    "keeps zero-total memory and future start times unavailable or clamped"
                    (let* ((sample
                            (%wp4-metrics-sample 1
                                                 (%wp4-metrics-record 104
                                                                      :resident-memory-bytes
                                                                      10
                                                                      :gpu-memory-bytes
                                                                      4
                                                                      :start-time-unix-seconds
                                                                      100)))
                           (row
                            (apply
                             (function
                              ntop.process.domain::process-row-from-samples)
                             nil
                             sample
                             104
                             (list :memory-total-bytes
                                   0
                                   :gpu-memory-total-bytes
                                   0
                                   :current-time-unix-seconds
                                   90))))
                      (cl-weave:expect
                       (list
                        (ntop.process.domain:process-row-memory-percent row)
                        (ntop.process.domain:process-row-gpu-memory-percent row)
                        (ntop.process.domain:process-row-elapsed-seconds row))
                       :to-equal
                       (list nil nil 0)))))

(cl-weave:describe "CPU of a process that started after the previous sample"
  (cl-weave:it-each
      (;; a previous sample, start time, expected percent
       (t 200 50)
       (t 100 50)
       (t 50 nil)
       (nil 200 nil)
       (t nil nil))
      "with a previous sample ~S and start time ~S is ~S"
      (previous-p start expected)
    (flet ((record (pid start)
             (%wp4-metrics-record pid :cpu-time-ns 500000000
                                      :start-time-unix-seconds start)))
      (let ((percent
              (ntop.process.domain:process-cpu-percent
               (and previous-p (%wp4-metrics-sample 0 (record 1 100)))
               (ntop.process.domain:make-process-sample
                :sampled-at 1 :processes (list (record 1 100) (record 2 start)))
               2 1)))
        (cl-weave:expect (and percent (round percent)) :to-be expected))))
  (cl-weave:it "keeps the CPU of a group that gains a process"
    (flet ((record (pid start cpu)
             (%wp4-metrics-record pid :name "sh" :cpu-time-ns cpu
                                      :start-time-unix-seconds start)))
      (let* ((previous (%wp4-metrics-sample 0 (record 1 100 0)))
             (current
               (ntop.process.domain:make-process-sample
                :sampled-at 1
                :processes (list (record 1 100 250000000)
                                 (record 2 101 500000000))))
             (rows (mapcar (lambda (pid)
                             (ntop.process.domain:process-row-from-samples
                              previous current pid :cpu-capacity 1))
                           '(1 2))))
        (cl-weave:expect
         (round (ntop.process.domain:process-row-cpu-percent
                 (first (ntop.process.domain:group-process-domain-rows rows :name))))
         :to-be 75)))))

(cl-weave:describe "process I/O rates in whole bytes"
  (cl-weave:it-each
   ((10 9997 999 "999B/s") (10 9999996 999999 "1000KB/s") (2 1 0 "0B/s")
    (2.0d0 3 1 "1B/s"))
   "drops the fraction of the rate over ~A seconds of ~A bytes"
   (elapsed bytes expected-rate expected-cell)
   (let ((rate (%wp4-read-bytes-per-second
                (%wp4-metrics-sample 0 (%wp4-metrics-record 91 :read-bytes 0))
                (%wp4-metrics-sample elapsed (%wp4-metrics-record 91 :read-bytes bytes))
                91)))
     (cl-weave:expect (list rate (ntop.ui:format-process-io-rate rate))
                      :to-equal (list expected-rate expected-cell)))))

(cl-weave:describe "Age of a process"
  (cl-weave:it-each
      (;; start time, current time, expected seconds
       (100.75d0 134 34)
       (100.75d0 134.5d0 34)
       (100 134 34)
       (134.25d0 134 0))
      "from ~S to ~S is ~S whole seconds"
      (start now expected)
    (cl-weave:expect
     (ntop.process.domain:process-row-elapsed-seconds
      (ntop.process.domain:process-row-from-samples
       nil
       (%wp4-metrics-sample
        1 (%wp4-metrics-record 1 :start-time-unix-seconds start))
       1 :current-time-unix-seconds now))
     :to-be expected)))
