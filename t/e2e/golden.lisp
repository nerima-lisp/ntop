(in-package #:ntop.e2e)

(defparameter *frame-quiet-seconds*
  0.3d0)

(defun %make-e2e-temporary-directory ()
  (loop for
    directory
    =
    (merge-pathnames
     (format nil "ntop-e2e-~d-~d/" (get-universal-time) (random 1000000000))
     (uiop:temporary-directory))
    unless
    (probe-file directory)
    do
    (ensure-directories-exist (merge-pathnames ".claim" directory))
    (let ((claim
           (open (merge-pathnames ".claim" directory)
                 :direction
                 :output
                 :if-exists
                 nil
                 :if-does-not-exist
                 :create)))
      (when claim
        (close claim)
        (return directory)))))

(defun %capture-btm-criterion (btm config-path
                                   cols
                                   rows
                                   rate
                                   timeout-seconds
                                   raw-path
                                   environment)
  (let ((session
         (launch-e2e-process btm
                             (list "-C" (namestring config-path))
                             rows
                             cols
                             :environment
                             environment
                             :timeout-seconds
                             timeout-seconds)))
    (unwind-protect
        (loop with
          raw-output
          =
          (make-array 0
                      :element-type
                      '(unsigned-byte 8)
                      :adjustable
                      t
                      :fill-pointer
                      0)
          with
          previous-view
          =
          nil
          do
          (multiple-value-bind (frame-octets)
              (pty-read-until-idle session
                                   :quiet-seconds
                                   *frame-quiet-seconds*
                                   :first-frame-not-before
                                   (* 3d0 (/ rate 1000d0))
                                   :timeout-seconds
                                   timeout-seconds)
            (%append-octets raw-output frame-octets)
            (let* ((grid (make-terminal-grid :rows rows :cols cols))
                   (view
                    (parse-ansi
                     (sb-ext:octets-to-string raw-output
                                              :external-format
                                              :utf-8)
                     grid
                     (lambda (value)
                       (declare (ignore value))
                       (project-criterion-grid grid))
                     (lambda (condition)
                       (error condition)))))
              (when
                  (and previous-view
                       (criterion-projections-equal-p previous-view view))
                (%write-octets raw-path raw-output)
                (return view))
              (setf previous-view view))))
      (close-e2e-session session))))

(defun parse-golden-size (text)
  "Return the (WIDTH HEIGHT) of the golden grid that TEXT names as WIDTHxHEIGHT."
  (or (find text (golden-dimensions)
            :key (lambda (dimension) (format nil "~{~dx~d~}" dimension))
            :test #'string=)
      (error "~s is not a golden size; use WIDTHxHEIGHT from the golden grid."
             text)))

(defun %attempt-golden-capture (run-number dimension capture)
  (let* ((started-at (%now))
         (view (handler-case (funcall capture)
                 (e2e-timeout () nil))))
    (format t "golden ~{~dx~d~} run=~d outcome=~:[timeout~;captured~] seconds=~,3f~%"
            dimension run-number view
            (%ticks-to-seconds (- (%now) started-at)))
    (force-output)
    view))

(defun %write-golden (view staging-directory output-directory dimension)
  (let* ((name (format nil "~{~d-~d~}.json" dimension))
         (staged (merge-pathnames name staging-directory)))
    (with-open-file (stream staged
                            :direction :output
                            :if-exists :supersede
                            :external-format :utf-8)
      (json-kit:write-json view stream)
      (terpri stream))
    (uiop:copy-file staged (merge-pathnames name output-directory))))

(defun capture-btm-goldens (&key (output "t/e2e/goldens/")
                                 (btm "btm")
                                 (rate 700)
                                 (timeout-seconds 12d0)
                                 sizes)
  "Replace the goldens whose two captures agree; return 1 if any size is left out.
SIZES lists (WIDTH HEIGHT) pairs and defaults to the whole golden grid."
  (unless (and (integerp rate) (plusp rate))
    (error "RATE must be a positive integer."))
  (unless (and (realp timeout-seconds)
               (> timeout-seconds
                  (+ (* 3d0 (/ rate 1000d0)) *frame-quiet-seconds*)))
    (error
     "TIMEOUT-SECONDS must exceed the first-frame delay and quiet interval."))
  (ensure-reference-btm btm)
  (let* ((dimensions
           (remove-duplicates (or sizes (golden-dimensions))
                              :test #'equal :from-end t))
         (temporary-root (%make-e2e-temporary-directory))
         (config-path (merge-pathnames "btm-config.toml" temporary-root))
         (staging-directory (merge-pathnames "goldens/" temporary-root))
         (home-directory (merge-pathnames "home/" temporary-root))
         (settings-directory (merge-pathnames "config/" temporary-root))
         (output-directory (uiop:ensure-directory-pathname (pathname output)))
         (environment
           (%route-environment (sb-ext:posix-environ)
                               home-directory settings-directory))
         (incomplete nil))
    (dolist (directory (list staging-directory home-directory
                             settings-directory output-directory))
      (ensure-directories-exist directory))
    (%write-text config-path (btm-config-string rate))
    (flet ((attempt (run-number dimension)
             (destructuring-bind (width height) dimension
               (%attempt-golden-capture
                run-number dimension
                (lambda ()
                  (%capture-btm-criterion
                   btm config-path width height rate timeout-seconds
                   (merge-pathnames
                    (format nil "run-~d-~d-~d.ansi" run-number width height)
                    temporary-root)
                   environment))))))
      (let ((first-views
              (loop for dimension in dimensions
                    collect (attempt 1 dimension))))
        (loop for dimension in dimensions
              for first-view in first-views
              for second-view = (and first-view (attempt 2 dimension))
              do (cond
                   ((or (null first-view) (null second-view))
                    (push (list dimension "timeout") incomplete))
                   ((equalp first-view second-view)
                    (%write-golden second-view staging-directory
                                   output-directory dimension))
                   (t (push (list dimension "mismatch") incomplete))))))
    (setf incomplete (nreverse incomplete))
    (format t "Validated ~d of ~d btm golden projections. Raw captures: ~a~%"
            (- (length dimensions) (length incomplete))
            (length dimensions)
            (namestring temporary-root))
    (loop for (dimension reason) in incomplete
          do (format t "INCOMPLETE ~{~dx~d~} ~a~%" dimension reason))
    (if incomplete 1 0)))
