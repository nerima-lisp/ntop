(in-package #:ntop.cli)

(defparameter *application-runner*
  #'ntop.app.infrastructure:run-application)

(defparameter *gc-interval-bytes* (* 16 1024 1024))

(defparameter *nursery-collections-before-promotion* 1000000)

(defun %configure-garbage-collection ()
  (setf (sb-ext:bytes-consed-between-gcs) *gc-interval-bytes*
        (sb-ext:generation-number-of-gcs-before-promotion 0)
        *nursery-collections-before-promotion*)
  (sb-ext:gc :gen 2))

#+(or darwin linux)
(defun %run-application (config)
  (let* ((clock (ntop.app.infrastructure:make-system-clock))
         (config
           (ntop.app.infrastructure:config-for-present-battery config clock))
         (composition
           (ntop.app.application:make-application-composition config))
         (collectors
           (ntop.app.infrastructure:make-platform-collectors
            config clock
            (lambda ()
              (ntop.app.application:application-composition-process-command-p
               composition)))))
    (funcall *application-runner*
             config
             collectors
             clock
             (ntop.app.application:application-composition-render composition)
             :on-action
             (ntop.app.application:application-composition-on-action composition)
             :on-snapshot
             (ntop.app.application:application-composition-on-snapshot composition)
             :on-terminal-change
             (ntop.app.application:application-composition-on-terminal-change composition)
             :history-stores
             (ntop.app.application:application-composition-history-stores composition))
    0))

#-(or darwin linux)
(defun %run-application (config)
  (declare (ignore config))
  1)

(defun %run-cli (argv)
  (handler-case
      (let* ((app (%make-cli-app))
             (invocation (cl-cli:parse-argv app argv)))
        (case (cl-cli:invocation-action invocation)
          (:help
           (cl-cli:print-app-help app)
           0)
          (:version
           (format t "ntop 0.1.0~%")
           0)
          (otherwise
           (multiple-value-bind (config status)
               (%config-from-invocation invocation)
             (if (zerop status)
                 (%run-application config)
                 (progn
                   (format *error-output* "Error: invalid command-line input.~%")
                   status))))))
    (cl-cli:cli-usage-error (condition)
      (format *error-output* "~A~%" condition)
      2)
    (ntop.app.infrastructure:terminal-unavailable (condition)
      (format *error-output* "Error: ~A~%" condition)
      1)))

(defun main (&optional argv)
  (%configure-garbage-collection)
  (sb-ext:exit :code (%run-cli (or argv sb-ext:*posix-argv*))))
