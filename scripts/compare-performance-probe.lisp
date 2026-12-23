;;; Measurement child of compare-performance.py. It loads ntop from CL_SOURCE_REGISTRY, runs
;;; NTOP_PERF_ITERATIONS passes over every collector after one warm-up pass, and prints one
;;; "NTOP_PERF ..." line per observation. With zero iterations it only compiles and loads.
;;; The passes run inside ntop's own command line entry point, so the runtime settings which that
;;; source makes at startup, such as the garbage collection interval, apply to them.
(require "asdf")
(require :sb-posix)

(asdf:load-system "ntop")

(defpackage #:ntop-performance-probe
  (:use #:common-lisp))

(in-package #:ntop-performance-probe)

(defparameter *ports*
  '((:cpu . ntop.shared.application:collect-cpu-sample)
    (:memory . ntop.shared.application:collect-memory-sample)
    (:gpu . ntop.shared.application:collect-gpu-sample)
    (:network . ntop.shared.application:collect-network-sample)
    (:disk . ntop.shared.application:collect-disk-sample)
    (:temperature . ntop.shared.application:collect-temperature-sample)
    (:battery . ntop.shared.application:collect-battery-sample)
    (:process . ntop.shared.application:collect-process-sample)))

(defun cpu-microseconds ()
  "CPU time of this process plus every child it has waited for."
  (loop for who in (list sb-unix:rusage_self sb-unix:rusage_children)
        sum (multiple-value-bind (ok user system) (sb-unix:unix-getrusage who)
              (unless ok
                (error "getrusage failed."))
              (+ user system))))

(defun collect (collector port)
  (let ((sample nil)
        (reason nil))
    (funcall (symbol-function port)
             collector
             (lambda (value) (setf sample value))
             (lambda (value) (setf reason value)))
    (unless (or sample reason)
      (error "Collector ~S did not answer." port))
    (values sample reason)))

(defun frequency-cores (sample)
  (count-if #'ntop.cpu.domain:cpu-core-value-frequency-mhz
            (ntop.cpu.domain:cpu-sample-core-values sample)))

(defun run-pass (collectors iteration)
  (loop for (key . port) in *ports*
        for collector = (getf collectors key)
        when collector
          do (let ((start (cpu-microseconds)))
               (multiple-value-bind (sample reason) (collect collector port)
                 (let ((elapsed (- (cpu-microseconds) start)))
                   (when iteration
                     (if reason
                         (format t "NTOP_PERF unavailable ~(~A~) ~(~A~)~%" key reason)
                         (format t "NTOP_PERF cpu ~D ~(~A~) ~D~%" iteration key elapsed))
                     (when (and sample (eq key :cpu))
                       (format t "NTOP_PERF cores ~D ~D~%"
                               iteration (frequency-cores sample)))
                     (when (and sample (eq key :process))
                       (format t "NTOP_PERF processes ~D ~D~%"
                               iteration
                               (length (ntop.process.domain:process-sample-processes
                                        sample))))))))))

(defun main ()
  (let ((iterations (parse-integer (sb-posix:getenv "NTOP_PERF_ITERATIONS")))
        (interval (parse-integer (sb-posix:getenv "NTOP_PERF_INTERVAL_MS"))))
    (when (plusp iterations)
      (setf ntop.cli::*application-runner*
            (lambda (config collectors &rest arguments)
              (declare (ignore config arguments))
              (run-pass collectors nil)
              (dotimes (iteration iterations)
                (sleep (/ interval 1000))
                (run-pass collectors iteration))
              (finish-output)))
      (ntop.cli:main (list "ntop" "--rate" (princ-to-string interval))))))

(main)
