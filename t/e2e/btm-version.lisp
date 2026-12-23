(in-package #:ntop.e2e)

(define-condition btm-version-mismatch (error)
  ((program :initarg :program :reader btm-version-mismatch-program)
   (expected :initarg :expected :reader btm-version-mismatch-expected)
   (reported :initarg :reported :reader btm-version-mismatch-reported))
  (:report
   (lambda (condition stream)
     (format stream "Expected btm ~a from ~a; it reported ~s."
             (btm-version-mismatch-expected condition)
             (btm-version-mismatch-program condition)
             (btm-version-mismatch-reported condition)))))

(defun %trim-version-text (text)
  (string-trim '(#\Space #\Tab #\Return #\Newline) text))

(defun reference-btm-version
    (&optional (pathname
                (asdf:system-relative-pathname
                 "ntop/e2e/support" "t/e2e/BTM_VERSION")))
  (let ((version (%trim-version-text (uiop:read-file-string pathname))))
    (unless (and (plusp (length version))
                 (every (lambda (character)
                          (or (char<= #\0 character #\9)
                              (char= character #\.)))
                        version))
      (error "Invalid btm reference version in ~a: ~s." pathname version))
    version))

(defun reported-btm-version (program)
  (let ((result
          (host-kit:run-program program '("--version")
                                :timeout 30d0
                                :max-output-characters 4096)))
    (unless (zerop (host-kit:process-result-exit-code result))
      (error "~a --version exited with status ~d."
             program (host-kit:process-result-exit-code result)))
    (%trim-version-text (host-kit:process-result-stdout result))))

(defun ensure-reference-btm (program)
  "Return PROGRAM, or signal BTM-VERSION-MISMATCH unless it is the reference btm."
  (let ((expected (reference-btm-version))
        (reported (reported-btm-version program)))
    (unless (string= reported (format nil "bottom ~a" expected))
      (error 'btm-version-mismatch
             :program program :expected expected :reported reported))
    program))
