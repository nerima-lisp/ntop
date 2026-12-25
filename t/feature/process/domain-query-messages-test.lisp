(in-package #:ntop.test)

(defun %query-error-message (query)
  (let ((syntax-error (process-query-test-syntax-error query)))
    (and syntax-error
         (ntop.process.domain:process-search-syntax-error-message syntax-error))))

(cl-weave:describe "process search messages"
  (cl-weave:it-each
      (("cpu >" "Missing value")
       ("time !=" "Missing value")
       ("cpu" "Missing argument for search prefix")
       ("pid" "Missing argument for search prefix")
       ("time" "Missing argument for search prefix")
       (" " "Invalid query")
       ("cpu 5" "Invalid query")
       ("time 5" "Invalid query")
       ("cpu > nope" "Invalid query")
       ("mem > 50MB" "Invalid query")
       ("memb > 50MB" "Invalid query")
       ("memb > 50 MB" nil)
       ("cpu > and" "Invalid query")
       ("cpu > )" "Invalid query")
       ("cpu = ! 5" "Invalid query")
       ("pid =" "Invalid query")
       ("a or" "Invalid query")
       ("a and" "Invalid query")
       ("(a or )" "Missing opening parentheses")
       ("(a and )" "Missing opening parentheses")
       ("(a or" "Invalid query")
       ("(cpu )" "Invalid query")
       ("(time )" "Invalid query")
       ("(pid )" "Missing closing parentheses")
       ("(pid = )" "Missing closing parentheses")
       (">=" "Comparison not valid here")
       ("(a) >" "Comparison not valid here")
       ("a and b >" "Comparison not valid here")
       ("!> a" "`!` must be followed by an expression; use `\"!\"` to match a literal `!`")
       ("a or )" "Missing opening parentheses")
       (")" "Missing opening parentheses")
       ("(" "Missing closing parentheses")
       ("(a" "Missing closing parentheses")
       ("()" "No values within parentheses group")
       ("\"a" "Missing closing quotation")
       ("a \"b" "Missing closing quotation")
       ("!\"a" "Missing closing quotation")
       ("(user = \"root)" "Missing closing parentheses")
       ("user = pid \"1" "Missing closing quotation")
       ("(pid \"1)" "Missing closing parentheses")
       ("!(pid \"1" "Missing closing parentheses")
       ("pid \"or cpu > 0" nil)
       ("pid \"or cpu >= 0" "Invalid query")
       ("pid \"1 or cpu >= 0" "Invalid query")
       ("pid \" and" "Invalid query")
       ("pid \" = 1" "Comparison not valid here")
       ("cpu = \"1" "Invalid query")
       ("cpu \"1" "Invalid query")
       ("time = \"1h" "expected number at 0")
       ("cpu > infinit" "Invalid query")
       ("a >" "Comparison not valid here")
       ("!" "`!` must be followed by an expression; use `\"!\"` to match a literal `!`")
       ("pid = !" "`!` is reserved; use `\"!\"` to match the literal character")
       ("state !" "`!` is reserved; use `\"!\"` to match the literal character")
       ("time = xyz" "expected number at 0")
       ("time = 1h?" "invalid character at 2")
       ("time > )" "expected number at 0")
       ("time > and" "expected number at 0")
       ("time = 1-" "invalid character at 1")
       ("time = 15" "time unit needed, for example 15sec or 15ms")
       ("time = .5" "expected number at 0")
       ("cpu > .5" nil))
      "query ~S reports ~S"
      (query message)
    (cl-weave:expect (%query-error-message query) :to-equal message))
  (cl-weave:it "reads a number without an integer part as a fraction"
    (cl-weave:expect
     (nth-value 0 (ntop.process.domain::parse-process-search "cpu > .5"))
     :to-equal '(:compare :cpu-percent :greater 0.5d0)))
  (cl-weave:it-each ((">") ("=") ("<") ("!="))
      "searches names for ~S at the start of an expression"
      (query)
    (dolist (text (list query (format nil "(~A)" query)))
      (cl-weave:expect
       (nth-value 0 (ntop.process.domain::parse-process-search text))
       :to-equal (list :match :name query))))
  (cl-weave:it "takes a closing parenthesis as the value of a text prefix"
    (cl-weave:expect
     (nth-value 0 (ntop.process.domain::parse-process-search "pid )"))
     :to-equal '(:match :pid ")")))
  (cl-weave:it "names the alternatives to a negated prefix keyword"
    (cl-weave:expect
     (%query-error-message "!cpu > 5")
     :to-equal
     (format nil "`!` cannot be applied to a prefix keyword; ~
                  use `!=`, `<=`, `>=` or group with `!(...)` instead")))
  (cl-weave:it "lists the time units it accepts"
    (cl-weave:expect
     (%query-error-message "time = 1fortnight")
     :to-equal
     (format nil "unknown time unit \"fortnight\", supported units: ~
                  ns, us/µs, ms, sec, min, hours, days, weeks, months, years ~
                  (and few variations)")))
  (cl-weave:it-each
      (("0" 0d0) ("1nanos" 1d-9) ("1µs" 1d-6) ("5us" 5d-6) ("2millis" 2d-3)
       ("1.5s" 1.5d0) ("2mins" 120d0) ("1.5h" 5400d0) ("1hr2m3s" 3723d0)
       ("1wk" 604800d0) ("1M" 2630016d0) ("1month" 2630016d0) ("1y" 31557600d0)
       ("1yr" 31557600d0) ("0.5y" 15778800d0) ("0001s" 1d0)
       ("18446744073709551615s" 18446744073709551615d0))
      "reads the duration ~S as ~S seconds"
      (text seconds)
    (cl-weave:expect
     (nth-value 0 (ntop.process.domain::parse-process-search
                   (concatenate 'string "time < " text)))
     :to-equal (list :compare :elapsed-seconds :less seconds)))
  (cl-weave:it-each
      (("abc" "expected number at 0") ("1." "invalid character at 1")
       ("1.s" "invalid character at 1") ("1-s" "invalid character at 1")
       ("1µs-" "invalid character at 4") ("1.5-" "invalid character at 3")
       ("07" "time unit needed, for example 7sec or 7ms")
       ("1.5" "time unit needed, for example 1sec or 1ms"))
      "explains why the duration ~S is rejected"
      (text message)
    (cl-weave:expect (%query-error-message (concatenate 'string "time < " text))
                     :to-equal message))
  (cl-weave:it-each (("1S") ("1Month") ("1MS") ("1nanosecond"))
      "rejects the unit of ~S, whose names are case-sensitive"
      (text)
    (cl-weave:expect
     (and (search "unknown time unit"
                  (%query-error-message (concatenate 'string "time < " text)))
          t)
     :to-be t))
  (cl-weave:it-each
      (("0.5ns") ("1.0001h") ("0.0000000001s") ("18446744073709551616s")
       ("18446744073709551615y") ("18446744073709551615s1s")
       ("1.18446744073709551616s") ("0.00000000000000000000s")
       ("100000000000000000000s") ("18446744073709551615ms"))
      "rejects ~S as out of range or too precise"
      (text)
    (cl-weave:expect
     (%query-error-message (concatenate 'string "time < " text))
     :to-equal
     (format nil "number is too large or cannot be represented without ~
                  a lack of precision (values below 1ns are not supported)"))))
