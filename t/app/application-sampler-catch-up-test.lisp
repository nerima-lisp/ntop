(in-package #:ntop.test)

(defun %sampler-run (collections &key (oversleeps '()))
  "Drive the sampler on a simulated clock in milliseconds.
The warm-up takes no time. Each later collection takes the next duration of COLLECTIONS, and
each wait oversleeps by the next entry of OVERSLEEPS. Return the start time of every published
collection and the number of waits."
  (let ((milliseconds 0)
        (warm-up-p t)
        (starts '())
        (waits 0)
        (remaining (copy-list collections)))
    (ntop.app.application:run-fixed-rate-sampler
     700
     (lambda () (/ milliseconds 1000))
     (lambda (seconds)
       (incf waits)
       (incf milliseconds (+ (ceiling (- (* 1000 seconds) 1/1000))
                             (if oversleeps (pop oversleeps) 0))))
     (lambda ()
       (if warm-up-p
           (setf warm-up-p nil)
           (progn
             (push milliseconds starts)
             (incf milliseconds (pop remaining)))))
     (lambda (sample) (declare (ignore sample)))
     (lambda () (null remaining)))
    (values (nreverse starts) waits)))

(cl-weave:describe "Fixed-rate sampler catch-up"
  (cl-weave:it "runs one immediate collection after a 3.5 second stall"
    (cl-weave:expect (%sampler-run '(3500 100 100 100))
                     :to-equal '(0 3500 4200 4900)))

  (cl-weave:it "keeps collecting without waits when every collection overruns"
    (multiple-value-bind (starts waits) (%sampler-run (make-list 8 :initial-element 800))
      (cl-weave:expect starts :to-equal '(0 800 1600 2400 3200 4000 4800 5600))
      (cl-weave:expect waits :to-equal 0)))

  (cl-weave:it "runs one collection after a wait that oversleeps and returns to the grid"
    (cl-weave:expect (%sampler-run '(100 100 100 100) :oversleeps '(5000))
                     :to-equal '(0 5700 6300 7000)))

  (cl-weave:it "never repeats a slot and jumps to the latest one that is due"
    (dolist (next '(0 1 5 9))
      (dotimes (tick 100)
        (let* ((now (+ 3 (/ tick 10)))
               (due (floor (- now 3) 7/10))
               (index (ntop.app.domain:latest-due-sample-index next 3 7/10 now)))
          (cl-weave:expect index :to-equal (max next due)))))))
