(in-package #:ntop.test)

(defun %network-rate-values (config elapsed bytes &optional (packets 0))
  "Return the legend texts of an interface that receives BYTES and PACKETS in ELAPSED."
  (ntop.network.presentation::%network-legend-values
   (%f4-sample (+ 1d0 elapsed) bytes 0 packets 0)
   (%f4-sample 1d0 0 0 0 0)
   nil config t))

(cl-weave:describe "network rates in btm units"
  (cl-weave:it-each
      ((:bit nil 1000 "8.0K/s") (:byte nil 1000 "1.0K/s")
       (:bit t 1024 "8.0Ki/s") (:byte t 1024 "1.0Ki/s"))
      "shows the basic mode rate in ~A with binary prefixes ~A"
      (unit binary-prefix-p bytes expected)
    (cl-weave:expect
     (first (%network-rate-values
             (ntop.shared.application:make-application-config
              :basic-p t :data-unit unit :binary-prefix-p binary-prefix-p)
             1 bytes))
     :to-equal expected))
  (cl-weave:it-each
      ((:bit 2 125 "500.0b/s") (:bit 8 497 "497.0b/s") (:bit 16 995 "497.0b/s")
       (:bit 100000 12499500 "999.0b/s") (:byte 2 1999 "999.0B/s")
       (:byte 1000 999 "0.0B/s"))
      "drops the fraction of a rate in ~A over ~A seconds of ~A bytes"
      (unit elapsed bytes expected)
    (cl-weave:expect
     (first (%network-rate-values
             (ntop.shared.application:make-application-config :data-unit unit)
             elapsed bytes))
     :to-equal expected))
  (cl-weave:it-each
      ((10 107 "10pkt/s") (10 109 "10pkt/s") (2 1 "0pkt/s") (2.0d0 4 "2pkt/s"))
      "drops the fraction of the packet rate over ~A seconds of ~A packets"
      (elapsed packets expected)
    (let ((config (ntop.shared.application:make-application-config)))
      (cl-weave:expect
       (fifth (%network-rate-values config elapsed 0 packets))
       :to-equal expected)
      (cl-weave:expect
       (search (format nil "~8@A" (subseq expected 0 (position #\p expected)))
               (ntop.network.presentation::%network-legend-name
                "RX" nil 0 (%f4-sample 1d0 0 0 0 0)
                (%f4-sample (+ 1d0 elapsed) 0 0 packets 0) :rx t config))
       :to-be-truthy)))
  (cl-weave:it-each
      ((101/100 100 1 :bit "0.0B") (1 100 1 :bit "100.0B") (10 1000 19 :bit "100.0B")
       (1 1000 1 :bit "1.0KB") (1 1000 1 :byte "1.0KB"))
      "averages truncated rates over ~A seconds of ~A bytes in ~A packets in ~A"
      (elapsed bytes packets unit expected)
    (cl-weave:expect
     (seventh (%network-rate-values
               (ntop.shared.application:make-application-config :data-unit unit)
               elapsed bytes packets))
     :to-equal expected))
  (cl-weave:it-each
      ((999999999999 :decimal 12d0 (" 0b" "1Kb" "1Mb" "1Gb" "1Tb"))
       (1000000000000 :decimal 15d0 (" 0b" "1Kb" "1Mb" "1Gb" "1Tb" "1Pb"))
       (1099511627775 :binary 40d0 ("  0b" "1Kib" "1Mib" "1Gib" "1Tib"))
       (1099511627776 :binary 50d0 ("  0b" "1Kib" "1Mib" "1Gib" "1Tib" "1Pib")))
      "labels a logarithmic axis for ~A with ~A prefixes up to ~A"
      (maximum prefix-system limit expected)
    (multiple-value-bind (upper labels)
        (ntop.network.presentation::%network-log-axis-data maximum prefix-system :bit)
      (cl-weave:expect upper :to-equal limit)
      (cl-weave:expect labels :to-equal expected))))
