(in-package #:ntop.test)

(cl-weave:describe "command-line start without a terminal"
  (cl-weave:it "prints one line and returns 1"
    (let* ((status nil)
           (message
             (with-output-to-string (*error-output*)
               (let ((ntop.cli::*application-runner*
                       (lambda (&rest arguments)
                         (declare (ignore arguments))
                         (error 'ntop.app.infrastructure:terminal-unavailable))))
                 (setf status (ntop.cli::%run-cli (list "ntop")))))))
      (cl-weave:expect status :to-be 1)
      (cl-weave:expect message
                       :to-equal
                       (format nil "Error: standard input is not a terminal~%")))))
