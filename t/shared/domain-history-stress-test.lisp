(in-package #:ntop.test)

(cl-weave:describe "retained time-series stress"
  (cl-weave:around-each (next)
    (let ((cl-weave:*property-seed* 20261024))
      (funcall next)))

  (cl-weave:it-property "ring length and order stay bounded for every append count"
      ((values
        (cl-weave:gen-tuple
         (cl-weave:gen-integer :min 0 :max 100))))
    (let* ((count (first values))
           (store (%history-test-store :retention 5d0
                                       :interval 1d0
                                       :window 5d0
                                       :minimum 1d0)))
      (loop for time from 0 below count
            do (%append-history-at store 0 time time))
      (let ((times (%history-times store 0 :start -1d0 :end 1000d0)))
        (cl-weave:expect
         (and (= (length times) (min count 6))
              (%strictly-increasing-p times)
              (if (zerop count)
                  (null times)
                  (= (car (last times)) (1- count))))
         :to-be t)))))
(defun %history-ring-lengths (store)
  (map 'list
       (lambda (ring)
         (length (ntop.shared.domain::%history-ring-timestamps ring)))
       (ntop.shared.domain::history-store-series store)))

(defun %expected-history-times (count retention)
  (loop for time from (max 0 (- count 1 retention)) below count
        collect (coerce time 'double-float)))

(cl-weave:describe "retained time-series storage"
  (cl-weave:around-each (next)
    (let ((cl-weave:*property-seed* 20261225))
      (funcall next)))

  (cl-weave:it-each ((604800 0.7d0) (86400000 0.25d0) (18446744073709551 0.25d0))
      "starts small for a retention of ~A seconds sampled every ~A seconds"
      (retention interval)
    (let ((store (ntop.shared.domain:make-history-store
                  2 :retention-seconds retention
                  :sample-interval-seconds interval)))
      (cl-weave:expect
       (every (lambda (length) (<= length 64)) (%history-ring-lengths store))
       :to-be t)
      (%append-history-range store 0 0 200)
      (cl-weave:expect
       (length (%history-times store 0 :start 0d0 :end 200d0))
       :to-be 201)
      (cl-weave:expect
       (every (lambda (length) (<= length 512)) (%history-ring-lengths store))
       :to-be t)))

  (cl-weave:it-each ((0) (1) (63) (64) (65) (127) (128) (129) (200) (201) (202)
                     (203) (264) (265) (402) (1000))
      "keeps exactly the retained samples after ~A appends"
      (count)
    (let ((store (%history-test-store :retention 200d0)))
      (loop for time below count
            do (%append-history-at store 0 time (and (oddp time) (* 2 time))))
      (let ((expected (%expected-history-times count 200)))
        (cl-weave:expect
         (equalp (%history-times store 0 :start -1d0 :end 2000d0) expected)
         :to-be t)
        (cl-weave:expect
         (equalp (%history-values store 0 :start -1d0 :end 2000d0)
                 (loop for time in expected
                       collect (and (oddp (round time)) (* 2 time))))
         :to-be t)
        (cl-weave:expect
         (every (lambda (length) (<= length 201)) (%history-ring-lengths store))
         :to-be t))))

  (cl-weave:it "keeps the samples in order when a wrapped ring grows"
    (let ((store (%history-test-store :retention 1000d0)))
      (%append-history-range store 0 0 63)
      (ntop.shared.domain:history-prune store 1040d0)
      (%append-history-range store 0 1041 1200)
      (cl-weave:expect
       (equalp (%history-times store 0 :start 0d0 :end 2000d0)
               (loop for time from 1041 to 1200
                     collect (coerce time 'double-float)))
       :to-be t)))

  (cl-weave:it "keeps a paused view while the live ring grows"
    (let ((store (%history-test-store :retention 1000d0 :window 1000d0)))
      (%append-history-range store 0 0 63)
      (ntop.shared.domain:history-pause store)
      (let ((paused (%history-times store 0)))
        (%append-history-range store 0 64 300)
        (cl-weave:expect (length paused) :to-be 64)
        (cl-weave:expect (equalp (%history-times store 0) paused) :to-be t)
        (ntop.shared.domain:history-resume store)
        (cl-weave:expect
         (length (%history-times store 0 :start 0d0 :end 1000d0))
         :to-be 301))))

  (cl-weave:it-property "slices match a filter over every retained sample"
      ((values
        (cl-weave:gen-tuple
         (cl-weave:gen-integer :min 0 :max 400)
         (cl-weave:gen-integer :min 1 :max 150)
         (cl-weave:gen-integer :min -5 :max 405)
         (cl-weave:gen-integer :min 0 :max 200))))
    (destructuring-bind (count retention start width) (coerce values 'list)
      (let ((store (%history-test-store :retention retention))
            (end (+ start width)))
        (loop for time below count
              do (%append-history-at store 0 time time))
        (cl-weave:expect
         (equalp (%history-times store 0 :start start :end end)
                 (remove-if-not (lambda (time) (<= start time end))
                                (%expected-history-times count retention)))
         :to-be t)))))

(cl-weave:describe "retained time-series boundary paths"
  (cl-weave:it "combines bounds across populated series"
    (let ((store (%history-test-store :series-count 2)))
      (%append-history-at store 0 5 50)
      (%append-history-at store 1 2 20)
      (multiple-value-bind (start end)
          (ntop.shared.domain:history-current-window store)
        (cl-weave:expect start :to-be 2d0)
        (cl-weave:expect end :to-be 5d0))))

  (cl-weave:it "rejects invalid samples, clocks, and explicit slice bounds"
    (let ((store (%history-test-store)))
      (cl-weave:expect
       (%signals-history-error-p
        (lambda ()
          (ntop.shared.domain:history-append store 0 :not-a-record 1)))
       :to-be t)
      (cl-weave:expect
       (%signals-history-error-p
        (lambda () (%append-history-at store 0 1 "not numeric")))
       :to-be t)
      (cl-weave:expect
       (%signals-history-error-p
        (lambda () (ntop.shared.domain:history-prune store "not a clock")))
       :to-be t)
      (cl-weave:expect
       (%signals-history-error-p
        (lambda () (ntop.shared.domain:history-slice store 0 :start 1)))
       :to-be t)
      (cl-weave:expect
       (%signals-history-error-p
        (lambda () (ntop.shared.domain:history-slice store 0 :start 2 :end 1)))
       :to-be t)))

  (cl-weave:it "reports pause state and resumes an unpaused or repeated pause"
    (let ((store (%history-test-store)))
      (cl-weave:expect (ntop.shared.domain:history-paused-p store) :to-be nil)
      (cl-weave:expect (ntop.shared.domain:history-resume store) :to-be nil)
      (%append-history-range store 0 0 5)
      (cl-weave:expect (ntop.shared.domain:history-pause store) :to-be t)
      (cl-weave:expect (ntop.shared.domain:history-pause store) :to-be t)
      (cl-weave:expect (ntop.shared.domain:history-paused-p store) :to-be t)
      (cl-weave:expect (ntop.shared.domain:history-resume store) :to-be t)
      (cl-weave:expect (ntop.shared.domain:history-paused-p store) :to-be nil)))

  (cl-weave:it "resumes live following after scrolling newer while paused"
    (let ((store (%history-test-store :retention 10d0 :window 3d0)))
      (%append-history-range store 0 0 5)
      (ntop.shared.domain:history-pause store)
      (ntop.shared.domain:history-scroll-older store)
      (cl-weave:expect
       (ntop.shared.domain:history-scroll-newer store)
       :to-be 5d0)
      (%append-history-at store 0 6 6)
      (ntop.shared.domain:history-resume store)
      (cl-weave:expect (%history-window-end store) :to-be 6d0))))
