(in-package #:ntop.shared.domain)

(defstruct (history-sample
            (:constructor %make-history-sample (sampled-at value))
            (:copier nil))
  (sampled-at 0d0 :type double-float)
  (value nil :type (or null double-float)))

(defstruct (%history-ring
            (:constructor %make-history-ring
                (timestamps values present head count last-time)))
  (timestamps nil :type (simple-array double-float (*)))
  (values nil :type (simple-array double-float (*)))
  (present nil :type simple-bit-vector)
  (head 0 :type fixnum)
  (count 0 :type fixnum)
  last-time)

(defstruct (history-store
            (:constructor %make-history-store
                (series retention sample-interval capacity zoom-step
                 minimum-window initial-window window-width)))
  series
  (retention 0d0 :type double-float)
  (sample-interval 0d0 :type double-float)
  (capacity 0 :type fixnum)
  (zoom-step 0d0 :type double-float)
  (minimum-window 0d0 :type double-float)
  (initial-window 0d0 :type double-float)
  (window-width 0d0 :type double-float)
  view-endpoint
  paused-rings
  (resume-follows-p nil)
  retention-clock)

(defparameter *initial-ring-length* 64)

(defun %positive-seconds (value name)
  (unless (and (realp value) (plusp value))
    (error "~A must be a positive real number." name))
  (coerce value 'double-float))

(defun %make-ring (capacity)
  (%make-history-ring
   (make-array capacity :element-type 'double-float :initial-element 0d0)
   (make-array capacity :element-type 'double-float :initial-element 0d0)
   (make-array capacity :element-type 'bit :initial-element 0)
   0 0 nil))

(defun make-history-store
    (series-count
     &key
       (retention-seconds 600d0)
       (sample-interval-seconds 0.7d0)
       (initial-window-seconds 60d0)
       (zoom-step-seconds 15d0)
       (minimum-window-seconds 30d0))
  (unless (and (integerp series-count) (plusp series-count))
    (error "SERIES-COUNT must be a positive integer."))
  (let* ((retention (%positive-seconds retention-seconds
                                        "RETENTION-SECONDS"))
         (sample-interval (%positive-seconds sample-interval-seconds
                                              "SAMPLE-INTERVAL-SECONDS"))
         (zoom-step (%positive-seconds zoom-step-seconds
                                       "ZOOM-STEP-SECONDS"))
         (minimum (%positive-seconds minimum-window-seconds
                                     "MINIMUM-WINDOW-SECONDS"))
         (initial (%positive-seconds initial-window-seconds
                                     "INITIAL-WINDOW-SECONDS"))
         (capacity (1+ (ceiling retention sample-interval)))
         (minimum-window (min minimum retention))
         (initial-window (max minimum-window (min retention initial))))
    (%make-history-store
     (map 'vector (lambda (ignore)
                    (declare (ignore ignore))
                    (%make-ring (min capacity *initial-ring-length*)))
          (make-array series-count))
     retention sample-interval capacity zoom-step
     minimum-window initial-window initial-window)))

(defun history-store-series-count (store)
  (length (history-store-series store)))

(defun history-store-retention-seconds (store)
  (history-store-retention store))

(defun history-store-sample-interval-seconds (store)
  (history-store-sample-interval store))

(defun history-store-zoom-step-seconds (store)
  (history-store-zoom-step store))

(defun history-store-window-width-seconds (store)
  (history-store-window-width store))

(defun history-paused-p (store)
  (not (null (history-store-paused-rings store))))

(defun %ring-index (ring offset)
  (mod (+ (%history-ring-head ring) offset)
       (length (%history-ring-timestamps ring))))

(defun %ring-oldest-time (ring)
  (when (plusp (%history-ring-count ring))
    (aref (%history-ring-timestamps ring)
          (%history-ring-head ring))))

(defun %ring-newest-time (ring)
  (when (plusp (%history-ring-count ring))
    (aref (%history-ring-timestamps ring)
          (%ring-index ring (1- (%history-ring-count ring))))))

(defun %bounds-for-rings (rings)
  (let ((oldest nil)
        (newest nil))
    (loop for ring across rings
          for ring-oldest = (%ring-oldest-time ring)
          for ring-newest = (%ring-newest-time ring)
          when ring-oldest
            do (setf oldest (if oldest (min oldest ring-oldest) ring-oldest)
                     newest (if newest (max newest ring-newest) ring-newest)))
    (values oldest newest)))

(defun %current-rings (store)
  (or (history-store-paused-rings store)
      (history-store-series store)))

(defun %source-bounds (store)
  (%bounds-for-rings (%current-rings store)))

(defun %clamp-live-endpoint (store)
  (unless (history-store-paused-rings store)
    (let ((endpoint (history-store-view-endpoint store)))
      (when endpoint
        (multiple-value-bind (oldest newest)
            (%bounds-for-rings (history-store-series store))
          (setf (history-store-view-endpoint store)
                (and oldest (max oldest (min newest endpoint)))))))))

(defun %prune-ring (ring cutoff)
  (let ((removed 0)
        (capacity (length (%history-ring-timestamps ring))))
    (loop while (and (plusp (%history-ring-count ring))
                     (< (%ring-oldest-time ring) cutoff))
          do (setf (%history-ring-head ring)
                   (mod (1+ (%history-ring-head ring)) capacity))
             (decf (%history-ring-count ring))
             (incf removed))
    removed))

(defun %prune-rings (rings cutoff)
  (loop for ring across rings
        sum (%prune-ring ring cutoff)))

(defun %copy-ring (ring capacity)
  "Return a ring of CAPACITY slots with the samples of RING, oldest first."
  (let* ((copy (%make-ring capacity))
         (head (%history-ring-head ring))
         (count (%history-ring-count ring))
         (unwrapped (min count (- (length (%history-ring-timestamps ring)) head))))
    (flet ((copy-samples (target source)
             (replace target source :start2 head :end2 (+ head unwrapped))
             (replace target source :start1 unwrapped :end2 (- count unwrapped))))
      (copy-samples (%history-ring-timestamps copy) (%history-ring-timestamps ring))
      (copy-samples (%history-ring-values copy) (%history-ring-values ring))
      (copy-samples (%history-ring-present copy) (%history-ring-present ring)))
    (setf (%history-ring-count copy) count
          (%history-ring-last-time copy) (%history-ring-last-time ring))
    copy))

(defun %copy-rings (rings)
  (map 'vector
       (lambda (ring) (%copy-ring ring (max 1 (%history-ring-count ring))))
       rings))

(defun %ensure-series-index (store series-index)
  (unless (and (integerp series-index)
               (<= 0 series-index)
               (< series-index (history-store-series-count store)))
    (error "SERIES-INDEX ~S is outside the history store." series-index)))

(defun %ring-with-free-slot (store series-index)
  (let* ((ring (aref (history-store-series store) series-index))
         (length (length (%history-ring-timestamps ring))))
    (if (< (%history-ring-count ring) length)
        ring
        (progn
          (when (>= length (history-store-capacity store))
            (setf (history-store-capacity store) (* 2 length)))
          (setf (aref (history-store-series store) series-index)
                (%copy-ring ring (min (* 2 length) (history-store-capacity store))))))))

(defun %store-ring-sample (store series-index timestamp value)
  (let* ((ring (aref (history-store-series store) series-index))
         (present (if value 1 0))
         (stored-value (if value (coerce value 'double-float) 0d0)))
    (unless (and (plusp (%history-ring-count ring))
                 (= timestamp (%history-ring-last-time ring)))
      (setf ring (%ring-with-free-slot store series-index))
      (incf (%history-ring-count ring)))
    (let ((index (%ring-index ring (1- (%history-ring-count ring)))))
      (setf (aref (%history-ring-timestamps ring) index) timestamp
            (aref (%history-ring-values ring) index) stored-value
            (sbit (%history-ring-present ring) index) present
            (%history-ring-last-time ring) timestamp))
    (%make-history-sample timestamp (if value stored-value nil))))

(defun history-append (store series-index sample-record value)
  (unless (typep sample-record 'sample-record)
    (error "SAMPLE-RECORD must satisfy the shared sample-record contract."))
  (unless (typep value 'measurement-value)
    (error "VALUE must be a real number or NIL."))
  (let ((timestamp
         (coerce (sample-record-sampled-at sample-record) 'double-float)))
    (%ensure-series-index store series-index)
    (let* ((ring (aref (history-store-series store) series-index))
           (last-time (%history-ring-last-time ring))
           (now (if (history-store-retention-clock store)
                    (max timestamp (history-store-retention-clock store))
                  timestamp))
           (cutoff (- now (history-store-retention store))))
      (when (and last-time (< timestamp last-time))
        (error "Samples for one series must have nondecreasing timestamps."))
      (%prune-rings (history-store-series store) cutoff)
      (setf (history-store-retention-clock store) now)
      (if (< timestamp cutoff)
          (progn
            (%clamp-live-endpoint store)
            :expired)
        (let ((result (%store-ring-sample store series-index timestamp value)))
          (%clamp-live-endpoint store)
          result)))))

(defun history-prune (store monotonic-seconds)
  (unless (realp monotonic-seconds)
    (error "MONOTONIC-SECONDS must be real."))
  (let ((now (coerce monotonic-seconds 'double-float)))
    (when (and (history-store-retention-clock store)
               (< now (history-store-retention-clock store)))
      (error "History pruning time must be nondecreasing."))
    (setf (history-store-retention-clock store) now)
    (prog1
        (%prune-rings (history-store-series store)
                      (- now (history-store-retention store)))
      (%clamp-live-endpoint store))))

(defun history-pause (store)
  (unless (history-store-paused-rings store)
    (multiple-value-bind (oldest newest)
        (%bounds-for-rings (history-store-series store))
      (declare (ignore oldest))
      (setf (history-store-paused-rings store)
            (%copy-rings (history-store-series store))
            (history-store-resume-follows-p store)
            (null (history-store-view-endpoint store))
            (history-store-view-endpoint store) newest)))
  (not (null (history-store-paused-rings store))))

(defun history-resume (store)
  (when (history-store-paused-rings store)
    (setf (history-store-paused-rings store) nil)
    (if (history-store-resume-follows-p store)
        (setf (history-store-view-endpoint store) nil)
      (%clamp-live-endpoint store))
    (setf (history-store-resume-follows-p store) nil)
    t))

(defun history-scroll-older (store)
  (multiple-value-bind (oldest newest) (%source-bounds store)
    (when newest
      (let* ((endpoint (or (history-store-view-endpoint store) newest))
             (next (max oldest
                        (- endpoint (history-store-window-width store)))))
        (setf (history-store-view-endpoint store) next
              (history-store-resume-follows-p store) nil)
        next))))

(defun history-scroll-newer (store)
  (multiple-value-bind (oldest newest) (%source-bounds store)
    (declare (ignore oldest))
    (when newest
      (let* ((endpoint (or (history-store-view-endpoint store) newest))
             (next (min newest
                        (+ endpoint (history-store-window-width store)))))
        (setf (history-store-view-endpoint store) next)
        (when (= next newest)
          (when (history-store-paused-rings store)
            (setf (history-store-resume-follows-p store) t))
          (unless (history-store-paused-rings store)
            (setf (history-store-view-endpoint store) nil)))
        next))))

(defun history-go-current (store)
  (multiple-value-bind (oldest newest) (%source-bounds store)
    (declare (ignore oldest))
    (setf (history-store-view-endpoint store)
          (if (history-store-paused-rings store) newest nil)
          (history-store-resume-follows-p store)
          (not (null (history-store-paused-rings store))))
    newest))

(defun history-current-window (store)
  (multiple-value-bind (oldest newest) (%source-bounds store)
    (declare (ignore oldest))
    (let ((endpoint (or (history-store-view-endpoint store) newest)))
      (if endpoint
          (values (- endpoint (history-store-window-width store))
                  endpoint)
        (values nil nil)))))

(defun history-set-window-width (store width)
  (let ((requested (%positive-seconds width "WINDOW-WIDTH")))
    (setf (history-store-window-width store)
          (max (history-store-minimum-window store)
               (min (history-store-retention store) requested)))))

(defun history-zoom-in (store)
  (setf (history-store-window-width store)
        (max (history-store-minimum-window store)
             (- (history-store-window-width store)
                (history-store-zoom-step store)))))

(defun history-zoom-out (store)
  (setf (history-store-window-width store)
        (min (history-store-retention store)
             (+ (history-store-window-width store)
                (history-store-zoom-step store)))))

(defun history-reset-zoom (store)
  (setf (history-store-window-width store)
        (history-store-initial-window store)))

(defun %first-offset-from (ring time)
  "Return the offset of the oldest sample at or after TIME, or the sample count."
  (let ((low 0)
        (high (%history-ring-count ring)))
    (loop while (< low high)
          for middle = (floor (+ low high) 2)
          do (if (< (aref (%history-ring-timestamps ring) (%ring-index ring middle))
                    time)
                 (setf low (1+ middle))
                 (setf high middle)))
    low))

(defun history-slice (store series-index &key start end)
  (%ensure-series-index store series-index)
  (let* ((rings (%current-rings store))
         (ring (aref rings series-index))
         (from start)
         (through end))
    (when (and (null from) (null through))
      (multiple-value-bind (oldest newest) (%source-bounds store)
        (declare (ignore oldest))
        (setf through (or (history-store-view-endpoint store) newest))
        (when through
          (setf from (- through (history-store-window-width store))))))
    (when (not (eq (null from) (null through)))
      (error "START and END must either both be supplied or both be omitted."))
    (when (and from through (> from through))
      (error "START must not be later than END."))
    (if (null from)
        #()
      (let ((samples (make-array 0 :adjustable t :fill-pointer 0)))
        (loop for offset from (%first-offset-from ring from)
                below (%history-ring-count ring)
              for index = (%ring-index ring offset)
              for timestamp = (aref (%history-ring-timestamps ring) index)
              while (<= timestamp through)
              do (vector-push-extend
                  (%make-history-sample
                   timestamp
                   (if (= 1 (sbit (%history-ring-present ring) index))
                       (aref (%history-ring-values ring) index)
                     nil))
                  samples))
        (coerce samples 'simple-vector)))))


