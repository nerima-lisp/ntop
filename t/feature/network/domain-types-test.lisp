(in-package #:ntop.test)

(cl-weave:describe "network domain types"
                   (cl-weave:it
                    "expands a value type into a copier-free defstruct"
                    (let ((expansion
                           (macroexpand-1
                            '(ntop.shared.domain:define-value-type
                              network-interface
                              (name nil)))))
                      (cl-weave:expect (car expansion) :to-be 'progn)
                      (cl-weave:expect (car (second expansion))
                                       :to-be 'defstruct)
                      (cl-weave:expect
                       (second (second (second expansion)))
                       :to-equal
                       '(:constructor make-network-interface-raw))
                      (cl-weave:expect
                       (third (second (second expansion)))
                       :to-equal
                       '(:copier nil))
                      (cl-weave:expect (car (third expansion)) :to-be 'defun)
                      (cl-weave:expect (second (third expansion))
                                       :to-be
                                       'make-network-interface)
                      (cl-weave:expect (car (fourth (third expansion)))
                                       :to-be
                                       'ntop.shared.domain::validate-typed-slots)))
                   (cl-weave:it
                    "includes the shared record in a sample type"
                    (let ((expansion
                           (macroexpand-1
                            '(ntop.shared.domain:define-sample-type
                              network-sample
                              (interfaces nil)))))
                      (cl-weave:expect (car expansion) :to-be 'progn)
                      (cl-weave:expect (car (second expansion))
                                       :to-be 'defstruct)
                      (cl-weave:expect
                       (second (second (second expansion)))
                       :to-equal
                       '(:include ntop.shared.domain:sample-record))
                      (cl-weave:expect
                       (third (second (second expansion)))
                       :to-equal
                       '(:constructor make-network-sample-raw))
                      (cl-weave:expect
                       (fourth (second (second expansion)))
                       :to-equal
                       '(:copier nil))
                      (cl-weave:expect (car (third expansion)) :to-be 'defun)
                      (cl-weave:expect (second (third expansion))
                                       :to-be
                                       'make-network-sample)
                      (cl-weave:expect (car (fourth (third expansion)))
                                       :to-be
                                       'ntop.shared.domain::validate-typed-slots)))
                   (cl-weave:it
                    "constructs a sample with an interface and timestamp"
                    (let* ((interface
                            (ntop.network.domain:make-network-interface :name
                                                                        "en0"
                                                                        :rx-bytes
                                                                        4096
                                                                        :tx-packets
                                                                        3))
                           (sample
                            (ntop.network.domain:make-network-sample :sampled-at
                                                                     21.0
                                                                     :interfaces
                                                                     (list
                                                                      interface))))
                      (cl-weave:expect
                       (ntop.shared.domain:sample-record-sampled-at sample)
                       :to-be
                       21.0)
                      (cl-weave:expect
                       (ntop.network.domain:network-interface-rx-bytes
                        interface)
                       :to-be
                       4096)
                      (cl-weave:expect
                       (ntop.network.domain:network-sample-interfaces sample)
                       :to-equal
                       (list interface))))
                   (cl-weave:it-each ((nil nil) (0 0))
                                     "preserves ~S as optional received bytes"
                                     (value expected)
                                     (let ((interface
                                            (ntop.network.domain:make-network-interface
                                             :rx-bytes
                                             value)))
                                       (cl-weave:expect
                                        (ntop.network.domain:network-interface-rx-bytes
                                         interface)
                                        :to-be
                                        expected))))

(cl-weave:it-each
 ((:name ntop.network.domain:make-network-interface
         ntop.network.domain:network-interface-name
         nil
         nil
         nil
         "en0"
         :invalid)
  (:rx-bytes ntop.network.domain:make-network-interface
             ntop.network.domain:network-interface-rx-bytes
             nil
             nil
             nil
             4096
             -1)
  (:tx-bytes ntop.network.domain:make-network-interface
             ntop.network.domain:network-interface-tx-bytes
             nil
             nil
             nil
             8192
             -1)
  (:rx-packets ntop.network.domain:make-network-interface
               ntop.network.domain:network-interface-rx-packets
               nil
               nil
               nil
               2
               -1)
  (:tx-packets ntop.network.domain:make-network-interface
               ntop.network.domain:network-interface-tx-packets
               nil
               nil
               nil
               3
               -1)
  (:interfaces ntop.network.domain:make-network-sample
               ntop.network.domain:network-sample-interfaces
               (:sampled-at 0.0)
               nil
               nil
               (:interface)
               :invalid))
 "checks typed network slot ~S"
 (initarg constructor
          accessor
          required-initargs
          default-value
          nil-value
          accepted-value
          invalid-value)
 (cl-weave:expect
  (constructor-slot-outcomes constructor
                             accessor
                             required-initargs
                             initarg
                             nil-value
                             accepted-value
                             invalid-value)
  :to-equal
  (list default-value nil-value accepted-value :type-error)))

(cl-weave:describe "network sample record sharing"
  (flet ((interface (name rx &optional (tx 1) (rx-packets 2) tx-packets)
           (ntop.network.domain:make-network-interface
            :name (and name (copy-seq name)) :rx-bytes rx :tx-bytes tx
            :rx-packets rx-packets :tx-packets tx-packets))
         (sample (time interfaces)
           (ntop.network.domain:make-network-sample :sampled-at time :interfaces interfaces))
         (rows (sample)
           (loop for row in (ntop.network.domain:network-sample-interfaces sample)
                 collect (list (ntop.network.domain:network-interface-name row)
                               (ntop.network.domain:network-interface-rx-bytes row)
                               (ntop.network.domain:network-interface-tx-bytes row)
                               (ntop.network.domain:network-interface-rx-packets row)
                               (ntop.network.domain:network-interface-tx-packets row)))))
    (cl-weave:it-each
        (("all unchanged" (("lo0" 5) ("en0" 7)) (("lo0" 5) ("en0" 7)) (t t))
         ("one changed" (("lo0" 5) ("en0" 7)) (("lo0" 5) ("en0" 8)) (t nil))
         ("name case changed" (("en0" 7)) (("EN0" 7)) (nil))
         ("transmit changed" (("en0" 7 1)) (("en0" 7 2)) (nil))
         ("received packets changed" (("en0" 7 1 2 3)) (("en0" 7 1 4 3)) (nil))
         ("sent packets changed" (("en0" 7 1 2 3)) (("en0" 7 1 2 4)) (nil))
         ("received bytes appeared" (("en0" nil 1 2 3)) (("en0" 0 1 2 3)) (nil))
         ("sent bytes appeared" (("en0" 7 nil 2 3)) (("en0" 7 0 2 3)) (nil))
         ("received packets appeared" (("en0" 7 1 nil 3)) (("en0" 7 1 0 3)) (nil))
         ("sent packets appeared" (("en0" 7 1 2 nil)) (("en0" 7 1 2 0)) (nil))
         ("interface added" (("en0" 7)) (("en0" 7) ("en1" 0)) (t nil))
         ("interface removed" (("lo0" 5) ("en0" 7)) (("lo0" 5)) (t))
         ("order changed" (("lo0" 5) ("en0" 7)) (("en0" 7) ("lo0" 5)) (nil nil))
         ("unnamed" ((nil 5)) ((nil 5)) (t))
         ("none before" () (("en0" 7)) (nil))
         ("none after" (("en0" 7)) () ()))
        "keeps every value and reuses only unchanged records: ~A"
        (case-name before after reused)
      (declare (ignore case-name))
      (let* ((previous (sample 1 (loop for row in before collect (apply #'interface row))))
             (current (sample 2 (loop for row in after collect (apply #'interface row))))
             (expected (rows current))
             (result (ntop.network.domain:share-network-interfaces current previous)))
        (cl-weave:expect (ntop.shared.domain:sample-record-sampled-at result) :to-equal 2)
        (cl-weave:expect (rows result) :to-equal expected)
        (cl-weave:expect
         (loop with olds = (ntop.network.domain:network-sample-interfaces previous)
               for row in (ntop.network.domain:network-sample-interfaces result)
               collect (and (member row olds :test #'eq) t))
         :to-equal reused)))

    (cl-weave:it "reuses the whole list when nothing changed"
      (let ((previous (sample 1 (list (interface "lo0" 5) (interface "en0" 7))))
            (current (sample 2 (list (interface "lo0" 5) (interface "en0" 7)))))
        (cl-weave:expect
         (eq (ntop.network.domain:network-sample-interfaces
              (ntop.network.domain:share-network-interfaces current previous))
             (ntop.network.domain:network-sample-interfaces previous))
         :to-be t)))))
