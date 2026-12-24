(in-package #:ntop.test)

(defparameter *command-test-line*
  "/opt/services/worker --listen 127.0.0.1:8080 --log-level warning")

(defun %collect-command-test-records ()
  "Return the records that the Darwin adapter makes while names are shown."
  (let ((records nil))
    (cl-weave:with-mocked-functions
        (((symbol-function 'ntop.platform.darwin::read-darwin-process-rows)
          (lambda (on-value &rest arguments)
            (declare (ignore arguments))
            (funcall on-value
                     (list (list :pid 41 :uid 0 :name "worker"
                                 :command *command-test-line*)))))
         ((symbol-function 'ntop.process.infrastructure::%darwin-ps-cpu-values)
          (lambda (&rest arguments)
            (declare (ignore arguments))
            (values (make-hash-table) nil))))
      (ntop.process.infrastructure::read-darwin-process-data
       (ntop.process.infrastructure:make-process-collector
        nil (ntop.shared.application:make-application-config))
       (lambda (processes signals)
         (declare (ignore signals))
         (setf records processes))
       (lambda (reason) (error "The sample failed: ~S" reason))))
    records))

(cl-weave:describe "Command column of a Darwin sample"
  (cl-weave:it-each ((()) (("Tab")) (("f")) (("f" "Tab")))
      "shows whole commands as soon as P is pressed after ~S"
      (keys)
    (let ((session (%open-display-session '())))
      (%display-session-collect session 5d0 (%collect-command-test-records))
      (apply #'%table-session-press session keys)
      (cl-weave:expect (%display-shown session "worker" *command-test-line*)
                       :to-equal '(t nil))
      (%table-session-press session "P")
      (cl-weave:expect (%display-shown session "Command" *command-test-line*)
                       :to-equal '(t t))
      (%table-session-press session "P")
      (cl-weave:expect (%display-shows-p session *command-test-line*)
                       :to-be nil))))
