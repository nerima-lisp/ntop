(in-package #:ntop.test)

(declaim (notinline sb-posix:kill))

(define-condition unfaked-signal (serious-condition)
  ((target :initarg :target :reader unfaked-signal-target)
   (signal-number :initarg :signal-number :reader unfaked-signal-number))
  (:report (lambda (condition stream)
             (format stream "The test did not fake signal ~S to ~S; nothing was sent."
                     (unfaked-signal-number condition)
                     (unfaked-signal-target condition))))
  (:documentation "A test reached the real signal path without a fake sender.
This is not an ERROR, so the kill dialog cannot handle it and hide it."))

(defvar *signal-recipients* '()
  "The only targets that real signals may reach, compared with EQUAL.")

(defvar *installed-signal-guards* '())

(defun %install-signal-guard (name guard)
  "Put GUARD in front of the current definition of NAME, unless that is a guard."
  (let ((current (fdefinition name)))
    (unless (member current *installed-signal-guards*)
      (setf (get name 'unguarded-definition) current))
    (push guard *installed-signal-guards*)
    (setf (fdefinition name) guard)))

(defun %require-signal-recipients (targets signal-number)
  (dolist (target targets)
    (unless (member target *signal-recipients* :test #'equal)
      (error 'unfaked-signal :target target :signal-number signal-number))))

(defun %guarded-kill (pid signal-number)
  (%require-signal-recipients (list pid) signal-number)
  (funcall (get 'sb-posix:kill 'unguarded-definition) pid signal-number))

(defun %guarded-send-process-signal (targets signal-number)
  (%require-signal-recipients (if (listp targets) targets (list targets))
                              signal-number)
  (funcall (get 'ntop.process.infrastructure:send-process-signal
                'unguarded-definition)
           targets signal-number))

(%install-signal-guard 'sb-posix:kill #'%guarded-kill)
(%install-signal-guard 'ntop.process.infrastructure:send-process-signal
                       #'%guarded-send-process-signal)

(defmacro with-signal-recipients ((&rest targets) &body body)
  "Run BODY with real signals allowed to TARGETS.
Name only this process, a child that the test started, or a target that cannot exist."
  `(let ((*signal-recipients* (list ,@targets)))
     ,@body))
