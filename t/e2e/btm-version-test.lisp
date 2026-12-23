(in-package #:ntop.e2e.test)

(defun %call-with-fake-btm (reported thunk)
  (uiop:with-temporary-file (:stream stream :pathname pathname)
    (format stream "#!/bin/sh~%printf '%s\\n' '~a'~%" reported)
    :close-stream
    (sb-posix:chmod (namestring pathname) #o700)
    (funcall thunk (namestring pathname))))

(cl-weave:describe
 "btm reference version"
 (cl-weave:it
  "reads one dotted version from the tracked file"
  (cl-weave:expect
   (every (lambda (character) (or (digit-char-p character) (char= character #\.)))
          (ntop.e2e::reference-btm-version))
   :to-be-truthy))
 (cl-weave:it
  "accepts the btm version named by the tracked file"
  (%call-with-fake-btm
   (format nil "bottom ~a" (ntop.e2e::reference-btm-version))
   (lambda (program)
     (cl-weave:expect (ntop.e2e::ensure-reference-btm program)
                      :to-equal program))))
 (cl-weave:it-each
  ((:older "bottom 0.14.9")
   (:longer-patch "bottom 0.15.01")
   (:prerelease "bottom 0.15.0-rc1")
   (:other-program "ntop 0.15.0")
   (:empty ""))
  "rejects a btm that reports a different version: ~A"
  (case-name reported)
  (declare (ignore case-name))
  (%call-with-fake-btm
   reported
   (lambda (program)
     (let ((condition
             (handler-case
                 (progn (ntop.e2e::ensure-reference-btm program) nil)
               (ntop.e2e::btm-version-mismatch (condition) condition))))
       (cl-weave:expect (typep condition 'ntop.e2e::btm-version-mismatch)
                        :to-be t)
       (cl-weave:expect
        (ntop.e2e::btm-version-mismatch-reported condition)
        :to-equal reported))))))
