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
     :to-equal expected)))
