(in-package #:ntop.test)

(cl-weave:describe
 "Darwin process names cut inside a UTF-8 character"
 (cl-weave:it
  "keeps a 16-byte kernel name and replaces the cut character"
  (let ((name (sb-ext:string-to-octets
               (make-string 6 :initial-element (code-char #x3042))
               :external-format :utf-8))
        (expected (concatenate
                   'string
                   (make-string 5 :initial-element (code-char #x3042))
                   (string (code-char #xFFFD))))
        (bsd (%f8a-darwin-test-octets 136))
        (kinfo (%f8a-darwin-test-octets 648)))
    (replace bsd name :start1 48 :end1 64)
    (replace kinfo name :start1 243 :end1 259)
    (cl-weave:expect
     (getf (ntop.platform.darwin::decode-darwin-proc-bsdinfo bsd) :name)
     :to-equal expected)
    (cl-weave:expect
     (getf (ntop.platform.darwin::decode-darwin-kinfo-proc kinfo) :name)
     :to-equal expected))))

(defun %procargs2-octets (count &rest strings)
  "Build a KERN_PROCARGS2 buffer: COUNT, then each of STRINGS with its terminator."
  (let ((header (%f8a-darwin-test-octets 4)))
    (%f8a-darwin-test-write-integer header 0 4 count)
    (apply #'concatenate
           '(vector (unsigned-byte 8))
           header
           (loop for string in strings
                 collect (if (stringp string)
                             (sb-ext:string-to-octets string :external-format :utf-8)
                             string)
                 collect #(0)))))

(cl-weave:describe
 "Darwin command lines from KERN_PROCARGS2"
 (cl-weave:it
  "keeps non-ASCII arguments, replaces invalid UTF-8, and stops before the environment"
  (let ((japanese (coerce (list (code-char #x65E5) (code-char #x672C)) 'string))
        (replacement (string (code-char #xFFFD))))
    (cl-weave:expect
     (ntop.platform.darwin::%darwin-procargs2-command
      (%procargs2-octets 4 "/bin/worker" #() "worker" japanese
                         #(98 97 100 255 227 129) "" "SECRET=1"))
     :to-equal (format nil "worker ~A bad~A~A" japanese replacement replacement))))
 (cl-weave:it
  "drops control characters as btm does"
  (cl-weave:expect
   (ntop.platform.darwin::%darwin-procargs2-command
    (%procargs2-octets 2 "/bin/sh" "sh"
                       (format nil "a~Cb~Cc~Cd" #\Tab #\Newline (code-char #x85))))
   :to-equal "sh abcd"))
 (cl-weave:it
  "stops at the end of a truncated or empty buffer"
  (cl-weave:expect
   (ntop.platform.darwin::%darwin-procargs2-command
    (%procargs2-octets 1000 "/bin/sh" "sh"))
   :to-equal "sh")
  (cl-weave:expect
   (ntop.platform.darwin::%darwin-procargs2-command
    (%procargs2-octets 1 "/bin/sh"))
   :to-be-null)
  (cl-weave:expect
   (ntop.platform.darwin::%darwin-procargs2-command
    (%f8a-darwin-test-octets 3))
   :to-be-null)))
