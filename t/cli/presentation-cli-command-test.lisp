(in-package #:ntop.test)

#+(or darwin linux)
(cl-weave:describe "Process command switch"
  (cl-weave:it "tells the collectors when P shows commands"
    (let ((command-p nil)
          (answers nil))
      (cl-weave:with-mocked-functions
          (((symbol-function 'ntop.app.infrastructure:make-platform-collectors)
            (lambda (config clock process-command-p)
              (declare (ignore config clock))
              (setf command-p process-command-p)
              nil)))
        (let ((ntop.cli::*application-runner*
                (lambda (config collectors clock render &key on-action
                         &allow-other-keys)
                  (declare (ignore config collectors clock render))
                  (let ((state (ntop.app.domain:make-app-state
                                :selected-widget :process)))
                    (push (funcall command-p) answers)
                    (dotimes (count 2)
                      (funcall on-action state
                               (ntop.app.domain:make-app-action
                                :kind :set-process-display-mode :value :command))
                      (push (funcall command-p) answers))))))
          (ntop.cli::%run-application
           (ntop.shared.application:make-application-config))))
      (cl-weave:expect (nreverse answers) :to-equal '(nil t nil)))))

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
