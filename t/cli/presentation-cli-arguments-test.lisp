(in-package #:ntop.test)

(defun cli-arguments-status (&rest arguments)
  (values (cli-test-captured-run arguments)))

(defun cli-arguments-config (&rest arguments)
  (nth-value 2 (cli-test-captured-run arguments)))

(cl-weave:describe "CLI arguments that btm also accepts or rejects"
  (cl-weave:it-each (("60S" nil) ("60Sec" nil) ("1MIN" nil) ("2milliseconds" nil)
                     ("99999999999999999999999" nil) ("18446744073709551616" nil)
                     ("18446744073709551615" 18446744073709551615)
                     ("213503982334d" 18446744073657600000) ("213503982335d" nil)
                     ("18446744073709551616ns" nil) ("18446744073710ms" nil)
                     ("+60000" 60000) ("+60s" nil) ("++1" nil) ("+" nil) ("-5" nil)
                     (" 60000" nil) ("60 s" 60000) (" 1m 30s " 90000) ("1m30" nil)
                     ("1M" 2630016000) ("1y" 31557600000) ("2wks" 1209600000)
                     ("1 000ms" 1000) ("1 m 3 0 s" 90000) ("1 0" nil) ("500 " nil)
                     ("5millis" 5) ("1500us" 1) ("999999nanos" 0) ("2µs" 0)
                     ("1.5s" nil) ("" nil) ("s" nil) ("0" 0))
      "reads the duration ~S as ~A milliseconds"
      (text expected)
    (cl-weave:expect (ntop.cli::%parse-duration-ms text) :to-equal expected))

  (cl-weave:it "skips every whitespace character around a duration"
    (dolist (code '(9 10 13 32 160 12288))
      (cl-weave:expect
       (ntop.cli::%parse-duration-ms (format nil "~C1~:*~Cs~:*~C" (code-char code)))
       :to-equal 1000)))

  (cl-weave:it-each ((("--retention" "99999999999999999999999") 1)
                     (("-t" "60S") 1) (("-t" "+60000") 0) (("-t=60s") 0)
                     (("-br=250") 0) (("-r=") 1) (("-r=-5") 1) (("--rate=-5") 1)
                     (("-t" "-5") 2) (("-r" "-5") 2) (("-d" "-5") 2)
                     (("--retention" "-5") 2) (("--rate" "-b") 2) (("-t" "--") 2)
                     (("--process-default-sort" "-x") 2) (("--rate" "-") 1)
                     (("-V" "--nosuch") 0) (("-h" "--nosuch") 0)
                     (("--version" "-t") 0) (("-bVx") 0) (("--help" "-V" "-x") 0)
                     (("--nosuch" "-V") 2) (("-xV") 2) (("foo" "-V") 2) (("-t" "-V") 2)
                     (("--default_widget_count" "18446744073709551616"
                       "--default_widget_type" "cpu") 2)
                     (("--default_widget_count" "18446744073709551615"
                       "--default_widget_type" "cpu") 0)
                     (("--default_widget_count" "-1" "--default_widget_type" "cpu") 0)
                     (("--BASIC" "-V") 2) (("--Rate=1s" "-V") 2) (("--HELP") 2)
                     (("--VERSION") 2) (("-V" "--BASIC") 0) (("--basic" "-V") 0)
                     (("--rate" "1M" "-V") 0) (("--rate=1M" "-V") 0)
                     (("--") 0))
      "exits for ~S with status ~A"
      (arguments expected)
    (cl-weave:expect (apply #'cli-arguments-status arguments) :to-equal expected))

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

  (cl-weave:it "reports a duration that is too long in one line"
    (cl-weave:expect
     (nth-value 4 (cli-test-captured-run '("--retention" "99999999999999999999999")))
     :to-equal (format nil "Error: invalid command-line input.~%")))

  (cl-weave:it "names an option written in capitals as the user typed it"
    (cl-weave:expect (nth-value 4 (cli-test-captured-run '("--BASIC=1")))
                     :to-equal (format nil "Unknown option: --BASIC~%")))

  (cl-weave:it "prints the version or the help, whichever comes first"
    (cl-weave:expect (nth-value 3 (cli-test-captured-run '("-bV" "-h")))
                     :to-equal (format nil "ntop 0.1.0~%"))
    (cl-weave:expect (search "ntop 0.1.0" (nth-value 3 (cli-test-captured-run '("-h" "-V"))))
                     :to-equal
                     (search "ntop 0.1.0" (nth-value 3 (cli-test-captured-run '("-h"))))))

  (cl-weave:it "keeps the value after an equals sign of a short option"
    (cl-weave:expect
     (ntop.shared.application:application-config-rate-ms
      (cli-arguments-config "-br=1s"))
     :to-equal 1000)))
