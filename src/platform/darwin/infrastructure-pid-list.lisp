(in-package #:ntop.platform.darwin)

  (defun decode-darwin-pid-buffer (octets &optional
                                          (width
                                           (getf +darwin-process-layout+
                                                 :pid-width)))
   (check-type octets (vector (unsigned-byte 8)))
   (check-type width (integer 1 *))
   (unless (zerop (mod (length octets) width))
    (error "A process or thread ID buffer must contain whole values."))
   (loop for offset from 0 below (length octets) by width
         for pid = (%darwin-process-integer octets offset width)
         when (plusp pid)
          collect pid))

  #+darwin
(defun %darwin-list-pids ()
  (let ((layout +darwin-process-layout+))
    (loop with capacity = (getf layout :initial-buffer-size)
          do (let* ((buffer (make-array capacity
                                        :element-type '(unsigned-byte 8)))
                    (count (sb-sys:with-pinned-objects (buffer)
                             (%proc-listpids
                              (getf layout :proc-listpids-type)
                              0 (sb-sys:vector-sap buffer) capacity))))
               (cond
                 ((minusp count)
                  (return (values nil :private-api-unavailable)))
                 ((< count capacity)
                  (return
                    (values (decode-darwin-pid-buffer
                             (subseq buffer 0 count))
                            nil)))
                 ((>= capacity (getf layout :maximum-buffer-size))
                  (return (values nil :read-failed)))
                 (t (setf capacity (* 2 capacity))))))))
