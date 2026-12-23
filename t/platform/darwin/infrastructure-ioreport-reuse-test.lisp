(in-package #:ntop.test)

#+darwin
(defclass %ioreport-reuse-clock () ())

#+darwin
(defmethod ntop.shared.domain:read-monotonic-time
    ((clock %ioreport-reuse-clock) on-time on-unavailable)
  (declare (ignore on-unavailable))
  (funcall on-time 1d0))

#+darwin
(defstruct (%ioreport-fake (:constructor %make-ioreport-fake ()))
  (tables '(("voltage-states1-sram" . (1000000))))
  (rows-p t)
  (listing-null-p nil)
  (null-sample-number nil)
  (listings 0)
  (table-reads 0)
  (samples 0)
  (sampled-subscriptions nil)
  (released nil))

#+darwin
(defun %call-with-ioreport-fake (fake function)
  "Call FUNCTION while listing N hands out subscription 100+N and channels 200+N."
  (cl-weave:with-mocked-functions
      (((symbol-function 'ntop.platform.darwin::%read-pmgr-dvfs-tables)
        (lambda ()
          (incf (%ioreport-fake-table-reads fake))
          (%ioreport-fake-tables fake)))
       ((symbol-function 'ntop.platform.darwin::%cf-string-create-with-c-string)
        (lambda (allocator name encoding)
          (declare (ignore allocator name encoding))
          (sb-sys:int-sap 1)))
       ((symbol-function 'ntop.platform.darwin::%ioreport-copy-channels)
        (lambda (&rest arguments)
          (declare (ignore arguments))
          (incf (%ioreport-fake-listings fake))
          (sb-sys:int-sap (if (%ioreport-fake-listing-null-p fake) 0 2))))
       ((symbol-function 'ntop.platform.darwin::%cf-dictionary-create-mutable-copy)
        (lambda (&rest arguments)
          (declare (ignore arguments))
          (sb-sys:int-sap 3)))
       ((symbol-function 'ntop.platform.darwin::%ioreport-create-subscription)
        (lambda (reporter channels subscribed identifier options)
          (declare (ignore reporter channels identifier options))
          (setf (sb-alien:deref subscribed)
                (sb-sys:int-sap (+ 200 (%ioreport-fake-listings fake))))
          (sb-sys:int-sap (+ 100 (%ioreport-fake-listings fake)))))
       ((symbol-function 'ntop.platform.darwin::%ioreport-create-samples)
        (lambda (subscription channels options)
          (declare (ignore channels options))
          (push (sb-sys:sap-int subscription)
                (%ioreport-fake-sampled-subscriptions fake))
          (sb-sys:int-sap
           (if (eql (incf (%ioreport-fake-samples fake))
                    (%ioreport-fake-null-sample-number fake))
               0
               4))))
       ((symbol-function 'ntop.platform.darwin::%ioreport-create-samples-delta)
        (lambda (&rest arguments)
          (declare (ignore arguments))
          (sb-sys:int-sap 5)))
       ((symbol-function 'ntop.platform.darwin::%ioreport-cpu-channel-data)
        (lambda (delta tables)
          (declare (ignore delta))
          (when (%ioreport-fake-rows-p fake)
            (list (list 0 '(("P0" . 1)) (cdr (first tables)))))))
       ((symbol-function 'ntop.platform.darwin::%ioreport-sleep)
        (lambda (seconds) (declare (ignore seconds))))
       ((symbol-function 'ntop.platform.darwin::%cf-release)
        (lambda (reference)
          (push (sb-sys:sap-int reference) (%ioreport-fake-released fake)))))
    (funcall function)))

#+darwin
(defun %ioreport-fake-session-releases (fake)
  (sort (remove-if (lambda (address) (< address 100))
                   (%ioreport-fake-released fake))
        #'<))

#+darwin
(defun %ioreport-reuse-read (cache)
  "Return :VALUE, or the reason the collection was unavailable."
  (let ((outcome nil))
    (ntop.platform.darwin::read-darwin-cpu-performance-state-data
     cache
     (lambda (data) (declare (ignore data)) (setf outcome :value))
     (lambda (reason) (setf outcome reason)))
    outcome))

#+darwin
(cl-weave:describe "Darwin CPU channel reuse"
  (cl-weave:it "lists channels, subscribes and reads tables once for three collections"
    (let ((fake (%make-ioreport-fake))
          (cache (ntop.platform.darwin::make-ioreport-cpu-session-cache)))
      (%call-with-ioreport-fake
       fake
       (lambda ()
         (cl-weave:expect
          (loop repeat 3 collect (%ioreport-reuse-read cache))
          :to-equal '(:value :value :value))))
      (cl-weave:expect (%ioreport-fake-listings fake) :to-be 1)
      (cl-weave:expect (%ioreport-fake-table-reads fake) :to-be 1)
      (cl-weave:expect (%ioreport-fake-sampled-subscriptions fake)
                       :to-equal '(101 101 101 101 101 101))
      (cl-weave:expect (%ioreport-fake-session-releases fake) :to-be-null)))

  (cl-weave:it "lists channels again after the listing fails"
    (let ((fake (%make-ioreport-fake))
          (cache (ntop.platform.darwin::make-ioreport-cpu-session-cache)))
      (%call-with-ioreport-fake
       fake
       (lambda ()
         (setf (%ioreport-fake-listing-null-p fake) t)
         (cl-weave:expect (%ioreport-reuse-read cache)
                          :to-be :private-api-unavailable)
         (setf (%ioreport-fake-listing-null-p fake) nil)
         (cl-weave:expect
          (loop repeat 2 collect (%ioreport-reuse-read cache))
          :to-equal '(:value :value))))
      (cl-weave:expect (%ioreport-fake-listings fake) :to-be 2)))

  (cl-weave:it-each ((3) (4))
      "releases a reused subscription when sample ~A fails, then subscribes again"
      (null-sample-number)
    (let ((fake (%make-ioreport-fake))
          (cache (ntop.platform.darwin::make-ioreport-cpu-session-cache)))
      (setf (%ioreport-fake-null-sample-number fake) null-sample-number)
      (%call-with-ioreport-fake
       fake
       (lambda ()
         (cl-weave:expect
          (loop repeat 4 collect (%ioreport-reuse-read cache))
          :to-equal '(:value :private-api-unavailable :value :value))))
      (cl-weave:expect (%ioreport-fake-listings fake) :to-be 2)
      (cl-weave:expect (%ioreport-fake-session-releases fake)
                       :to-equal '(101 201))))

  (cl-weave:it "reads tables again after they were empty"
    (let ((fake (%make-ioreport-fake))
          (cache (ntop.platform.darwin::make-ioreport-cpu-session-cache))
          (tables '(("voltage-states1-sram" . (1000000)))))
      (setf (%ioreport-fake-tables fake) '(("voltage-states1-sram")))
      (%call-with-ioreport-fake
       fake
       (lambda ()
         (cl-weave:expect (%ioreport-reuse-read cache) :to-be :not-present)
         (cl-weave:expect (%ioreport-fake-session-releases fake)
                          :to-equal '(101 201))
         (setf (%ioreport-fake-tables fake) tables)
         (cl-weave:expect
          (loop repeat 2 collect (%ioreport-reuse-read cache))
          :to-equal '(:value :value))))
      (cl-weave:expect (%ioreport-fake-table-reads fake) :to-be 2)
      (cl-weave:expect (%ioreport-fake-listings fake) :to-be 2)))

  (cl-weave:it "does not keep a subscription while any table is malformed"
    (let ((fake (%make-ioreport-fake))
          (cache (ntop.platform.darwin::make-ioreport-cpu-session-cache)))
      (setf (%ioreport-fake-tables fake)
            '(("voltage-states1-sram" . (1000000))
              ("voltage-states5-sram" . :invalid)))
      (%call-with-ioreport-fake
       fake
       (lambda ()
         (cl-weave:expect
          (loop repeat 2 collect (%ioreport-reuse-read cache))
          :to-equal '(:value :value))))
      (cl-weave:expect (%ioreport-fake-listings fake) :to-be 2)
      (cl-weave:expect (%ioreport-fake-session-releases fake)
                       :to-equal '(101 102 201 202))))

  (cl-weave:it "keeps the subscription when a collection reports no known core"
    (let ((fake (%make-ioreport-fake))
          (cache (ntop.platform.darwin::make-ioreport-cpu-session-cache)))
      (setf (%ioreport-fake-rows-p fake) nil)
      (%call-with-ioreport-fake
       fake
       (lambda ()
         (cl-weave:expect (%ioreport-reuse-read cache) :to-be :not-present)
         (setf (%ioreport-fake-rows-p fake) t)
         (cl-weave:expect (%ioreport-reuse-read cache) :to-be :value)))
      (cl-weave:expect (%ioreport-fake-listings fake) :to-be 1)))

  (cl-weave:it "gives every collector its own subscription"
    (let ((fake (%make-ioreport-fake)))
      (cl-weave:with-mocked-functions
          (((symbol-function
             'ntop.cpu.infrastructure::%read-darwin-processor-cpu-load-info)
            (lambda (on-value on-unavailable)
              (declare (ignore on-unavailable))
              (funcall on-value 0
                       (make-array 0 :element-type '(unsigned-byte 8))))))
        (%call-with-ioreport-fake
         fake
         (lambda ()
           (dolist (collector
                    (loop repeat 2
                          collect (ntop.cpu.infrastructure:make-cpu-collector
                                   :clock (make-instance '%ioreport-reuse-clock))))
             (loop repeat 3
                   do (ntop.shared.application:collect-cpu-sample
                       collector #'identity #'error))))))
      (cl-weave:expect (%ioreport-fake-listings fake) :to-be 2)
      (cl-weave:expect
       (remove-duplicates (%ioreport-fake-sampled-subscriptions fake))
       :to-equal '(102 101)))))
