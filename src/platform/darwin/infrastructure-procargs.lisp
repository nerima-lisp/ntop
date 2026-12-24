(in-package #:ntop.platform.darwin)

(defun %darwin-process-path-basename (path)
  (when (and (stringp path) (plusp (length path)))
    (let* ((start (1+ (or (position #\/ path :from-end t) -1)))
           (basename (subseq path start)))
      (and (plusp (length basename)) basename))))

(defun %darwin-procargs2-executable-path (octets)
  (check-type octets (vector (unsigned-byte 8)))
  (when (>= (length octets) 4)
    (let* ((argument-count
             (decode-little-endian-signed octets :start 0 :end 4))
           (path-start 4)
           (path-end (or (position 0 octets :start path-start)
                         (length octets))))
      (when (and (not (minusp argument-count)) (< path-start path-end))
        (decode-c-string octets :start path-start :end path-end)))))

(defun %darwin-procargs2-command (octets)
  "Return the arguments in a KERN_PROCARGS2 buffer as btm shows them, or NIL.
Empty arguments and control characters are dropped and the environment is not read."
  (check-type octets (vector (unsigned-byte 8)))
  (when (>= (length octets) 4)
    (let* ((size (length octets))
           (path-end (position 0 octets :start 4))
           (start (and path-end (position-if #'plusp octets :start path-end)))
           (arguments
             (loop repeat (decode-little-endian-signed octets :start 0 :end 4)
                   while (and start (< start size))
                   for end = (or (position 0 octets :start start) size)
                   when (< start end)
                     collect (decode-c-string octets :start start :end end)
                   do (setf start (1+ end))))
           (command
             (remove-if (lambda (character)
                          (let ((code (char-code character)))
                            (or (< code #x20) (<= #x7F code #x9F))))
                        (format nil "~{~A~^ ~}" arguments))))
      (and (plusp (length command)) command))))
