(in-package #:ntop.network.domain)

(ntop.shared.domain:define-value-type network-interface
  (name nil :type (or null string))
  (rx-bytes nil :type (or null ntop.shared.domain:measurement-counter))
  (tx-bytes nil :type (or null ntop.shared.domain:measurement-counter))
  (rx-packets nil :type (or null ntop.shared.domain:measurement-counter))
  (tx-packets nil :type (or null ntop.shared.domain:measurement-counter)))

(ntop.shared.domain:define-sample-type network-sample
  (interfaces nil :type list))

(defun %network-interface-equal-p (left right)
  (and (equal (network-interface-name left) (network-interface-name right))
       (eql (network-interface-rx-bytes left) (network-interface-rx-bytes right))
       (eql (network-interface-tx-bytes left) (network-interface-tx-bytes right))
       (eql (network-interface-rx-packets left) (network-interface-rx-packets right))
       (eql (network-interface-tx-packets left) (network-interface-tx-packets right))))

(defun share-network-interfaces (sample previous)
  "Returns a sample equal to SAMPLE that reuses the unchanged interface records of PREVIOUS."
  (let* ((earlier (network-sample-interfaces previous))
         (remaining earlier)
         (interfaces
          (loop for interface in (network-sample-interfaces sample)
                for candidate = (pop remaining)
                collect (if (and candidate (%network-interface-equal-p candidate interface))
                            candidate
                            interface))))
    (make-network-sample
     :sampled-at (ntop.shared.domain:sample-record-sampled-at sample)
     :interfaces (if (and (= (length interfaces) (length earlier))
                          (every #'eq interfaces earlier))
                     earlier
                     interfaces))))
