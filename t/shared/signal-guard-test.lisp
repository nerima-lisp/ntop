(in-package #:ntop.test)

(defparameter +missing-pid+ 2147483647
  "A PID above the limit of every supported system.")

(defun %unfaked-target (function)
  "Call FUNCTION and return the target that the signal guard stopped, if any."
  (handler-case (progn (funcall function) nil)
    (unfaked-signal (condition) (unfaked-signal-target condition))
    (error () nil)))

(cl-weave:describe
 "signal guard"
 (cl-weave:it
  "stops a kill dialog whose sender was not faked"
  (let* ((signal (ntop.process.domain:make-process-signal
                  :operating-system "Darwin" :name "NULL" :number 0))
         (config (ntop.shared.application:make-application-config))
         (state (ntop.process.application:select-process-signal
                 (ntop.process.application:make-process-termination-state
                  :target-pids (list +missing-pid+))
                 (ntop.process.domain:make-process-sample
                  :sampled-at 0d0 :signals (list signal))
                 "NULL")))
    (cl-weave:expect
     (%unfaked-target
      (lambda ()
        (ntop.process.application:send-process-termination
         state config
         (ntop.app.application::application-composition-process-signal-sender
          (ntop.app.application:make-application-composition config)))))
     :to-be +missing-pid+)))
 (cl-weave:it
  "stops a direct kill"
  (cl-weave:expect
   (%unfaked-target (lambda () (sb-posix:kill +missing-pid+ 0)))
   :to-be +missing-pid+))
 (cl-weave:it
  "stops every target when one of them is not a named recipient"
  (with-signal-recipients ((sb-posix:getpid))
    (cl-weave:expect
     (%unfaked-target
      (lambda ()
        (ntop.process.infrastructure:send-process-signal
         (list (sb-posix:getpid) +missing-pid+) 0)))
     :to-be +missing-pid+)))
 (cl-weave:it
  "covers every file of the product that calls kill directly"
  (cl-weave:expect
   (loop for file in (uiop:directory-files
                      (asdf:system-relative-pathname "ntop" "src/") "**/*.lisp")
         for text = (string-downcase (uiop:read-file-string file))
         when (some (lambda (call) (search call text))
                    '("(sb-posix:kill" "(sb-posix::kill" "killpg"
                      "sb-ext:process-kill" "\"kill\"" "\"pkill\""))
           collect (file-namestring file))
   :to-equal '("infrastructure-collector.lisp")))
 (cl-weave:it
  "lets a signal reach a named recipient"
  (with-signal-recipients (+missing-pid+)
    (cl-weave:expect
     (lambda ()
       (ntop.process.infrastructure:send-process-signal (list +missing-pid+) 0))
     :to-throw 'ntop.process.application:process-signal-failure))))
