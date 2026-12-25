(in-package #:ntop.test)

(cl-weave:describe "Darwin kinfo_proc priorities"
  (cl-weave:it "maps the PID of every kinfo_proc to its priority"
    (let ((kinfo (%f8a-darwin-test-octets (* 2 648))))
      (loop for (pid priority) in '((41 17) (70000 46))
            for start from 0 by 648
            do (%f8a-darwin-test-write-integer kinfo (+ start 40) 4 pid)
               (%f8a-darwin-test-write-integer kinfo (+ start 240) 1 priority))
      (let ((priorities
              (ntop.platform.darwin::decode-darwin-kinfo-priorities kinfo)))
        (cl-weave:expect (hash-table-count priorities) :to-be 2)
        (cl-weave:expect (gethash 41 priorities) :to-be 17)
        (cl-weave:expect (gethash 70000 priorities) :to-be 46))))
  (cl-weave:it "rejects a kinfo_proc array cut short"
    (cl-weave:expect
     (lambda ()
       (ntop.platform.darwin::decode-darwin-kinfo-priorities
        (%f8a-darwin-test-octets 649)))
     :to-throw 'error)))

#+darwin
(cl-weave:describe "Darwin process priority"
  (cl-weave:it "gives every row the priority of its kinfo_proc"
    (let ((kinfo (%f8a-darwin-test-octets (* 2 648)))
          (failures-left 1)
          (mibs nil))
      (loop for (pid priority) in '((41 17) (42 46))
            for start from 0 by 648
            do (%f8a-darwin-test-write-integer kinfo (+ start 40) 4 pid)
               (%f8a-darwin-test-write-integer kinfo (+ start 240) 1 priority))
      (flet ((priorities ()
               (let ((result nil))
                 (ntop.platform.darwin:read-darwin-process-rows
                  (lambda (rows)
                    (setf result
                          (mapcar (lambda (row) (getf row :priority)) rows)))
                  (lambda (reason) (error "The sample failed: ~S" reason)))
                 result)))
        (cl-weave:with-mocked-functions
            (((symbol-function 'ntop.platform.darwin::%darwin-list-pids)
              (lambda () (values (list 43 42 41) nil)))
             ((symbol-function 'ntop.platform.darwin::%darwin-process-row)
              (lambda (pid &rest arguments)
                (declare (ignore arguments))
                (list :pid pid :priority (and (= pid 43) 31))))
             ((symbol-function 'ntop.platform.darwin::%darwin-sysctl)
              (lambda (mib)
                (push mib mibs)
                (if (plusp failures-left)
                    (progn (decf failures-left) nil)
                    kinfo))))
          (cl-weave:expect (priorities) :to-equal '(31 46 17))
          (cl-weave:expect mibs :to-equal '((1 14 0) (1 14 0)))
          (setf failures-left 10 mibs nil)
          (cl-weave:expect (priorities) :to-equal '(31 nil nil))
          (cl-weave:expect (length mibs) :to-be 3))))))
