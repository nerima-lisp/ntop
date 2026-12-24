(in-package #:ntop.test)

(defun cli-arguments-status (&rest arguments)
  (values (cli-test-captured-run arguments)))

(defun cli-arguments-config (&rest arguments)
  (nth-value 2 (cli-test-captured-run arguments)))

(cl-weave:describe "CLI retention limits"
  (cl-weave:it-each (("0" 1/1000) ("1ns" 1/1000) ("1ms" 1/1000) ("7d" 604800)
                     ("18446744073709551615" 18446744073709551615/1000))
      "starts with a retention of ~A"
      (text seconds)
    (let ((config (cli-arguments-config "--retention" text)))
      (cl-weave:expect
       (ntop.shared.application:application-config-retention-seconds config)
       :to-equal seconds)
      (cl-weave:expect
       (ntop.shared.domain::history-store-p
        (ntop.app.application::%make-composition-history-store config))
       :to-be t)))

  (cl-weave:it-each (("18446744073709551616") ("99999999999999999999999") ("213503982335d"))
      "reports a retention of ~A in one line"
      (text)
    (multiple-value-bind (status calls config output errors)
        (cli-test-captured-run (list "--retention" text))
      (declare (ignore calls config output))
      (cl-weave:expect status :to-be 1)
      (cl-weave:expect errors
                       :to-equal (format nil "Error: invalid command-line input.~%")))))

(cl-weave:describe "CLI arguments that ntop reads differently from btm"
  (cl-weave:it-each (("60S" 60000) ("1MIN" 60000) ("1M" 60000) ("2milliseconds" 2)
                     ("500 " 500) ("1y" 31536000000) ("+60000" nil) ("1 000ms" nil)
                     ("1500millis" nil) ("2wks" nil) ("1month" nil))
      "reads the duration ~S as ~A milliseconds"
      (text expected)
    (cl-weave:expect (ntop.cli::%parse-duration-ms text) :to-equal expected))

  (cl-weave:it-each ((("-t" "60S") 0) (("-t" "99999999999999999999999") 0)
                     (("-r=250") 1) (("-br=250") 1) (("-t" "-5") 1) (("--rate" "-b") 1)
                     (("-V" "--nosuch") 2) (("-h" "--nosuch") 2) (("-bVx") 2)
                     (("--BASIC" "-V") 0)
                     (("--default_widget_count" "18446744073709551616"
                       "--default_widget_type" "cpu") 0))
      "exits for ~S with status ~A"
      (arguments expected)
    (cl-weave:expect (apply #'cli-arguments-status arguments) :to-equal expected)))
