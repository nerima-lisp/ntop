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
                  ns, us, ms, sec, min, hours, days, weeks (and few variations)"))))
