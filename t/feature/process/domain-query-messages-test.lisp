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
       ("(a or )" "Invalid query")
       ("a or )" "Missing opening parentheses")
       (")" "Missing opening parentheses")
       ("(" "Missing closing parentheses")
       ("(a" "Missing closing parentheses")
       ("()" "No values within parentheses group")
       ("\"a" "Missing closing quotation")
       ("a >" "Comparison not valid here")
       ("!" "`!` must be followed by an expression; use `\"!\"` to match a literal `!`")
       ("pid = !" "`!` is reserved; use `\"!\"` to match the literal character")
       ("state !" "`!` is reserved; use `\"!\"` to match the literal character")
       ("time = xyz" "expected number at 0")
       ("time = 1h?" "invalid character at 2")
       ("time > )" "expected number at 0")
       ("time > and" "expected number at 0")
       ("time = 1-" "invalid character at 1")
       ("time = 15" "time unit needed, for example 15sec or 15ms"))
      "query ~S reports ~S"
      (query message)
    (cl-weave:expect (%query-error-message query) :to-equal message))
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
                  ns, us, ms, sec, min, hours, days, weeks (and few variations)"))))
