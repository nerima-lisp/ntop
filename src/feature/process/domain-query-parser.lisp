(in-package #:ntop.process.domain)
(defun %process-search-ascii-digit-p (character)
  (and (char<= #\0 character) (char<= character #\9)))
(defun %process-search-infinity (negative-p)
  (if negative-p
      sb-ext:double-float-negative-infinity
      sb-ext:double-float-positive-infinity))
(defun %process-search-double (value)
  "Return the double float nearest to the rational VALUE, or an infinity beyond them."
  (let ((largest (rational most-positive-double-float)))
    (if (>= (abs value) (- (expt 2 1024) (expt 2 970)))
        (%process-search-infinity (minusp value))
        (handler-case (coerce (max (- largest) (min largest value)) 'double-float)
          (floating-point-underflow () 0d0)))))
(defun %process-search-special-number (text)
  "Return the infinity or :NAN that TEXT names, or NIL."
  (let* ((sign (and (plusp (length text)) (find (char text 0) "+-")))
         (name (if sign (subseq text 1) text)))
    (cond ((string-equal name "nan") :nan)
          ((member name '("inf" "infinity") :test #'string-equal)
           (%process-search-infinity (eql sign #\-))))))
(defun %process-search-scaled-number (value multiplier)
  (if (or (eq value :nan) (sb-ext:float-infinity-p value))
      value
      (%process-search-double (* (rational value) (rational multiplier)))))
(defun %process-search-decimal-value (negative-p digits exponent)
  "Return the double float of the integer DIGITS times ten to the EXPONENT."
  (let* ((significant (string-left-trim "0" digits))
         (magnitude (+ (length significant) exponent)))
    (cond ((or (string= significant "") (< magnitude -324)) 0d0)
          ((> magnitude 309) (%process-search-infinity negative-p))
          (t (%process-search-double
              (* (if negative-p -1 1)
                 (parse-integer significant)
                 (expt 10 exponent)))))))
(defun %parse-process-search-decimal (state token)
  (let* ((text (%process-search-token-value token))
         (length (length text))
         (cursor 0))
    (when (> length 128)
      (%signal-process-search-token-error
       state token "Numeric value exceeds the supported length."))
    (when (and (> length 0) (find (char text 0) "+-"))
      (incf cursor))
    (let* ((exponent-marker
             (position-if (lambda (character) (find character "eE"))
                          text :start cursor))
           (mantissa-end (or exponent-marker length))
           (decimal-point (position #\. text :start cursor :end mantissa-end))
           (integer-end (or decimal-point mantissa-end))
           (fraction-start (if decimal-point (1+ decimal-point) mantissa-end))
           (integer-count (- integer-end cursor))
           (fraction-count (- mantissa-end fraction-start))
           (exponent-text (and exponent-marker (subseq text (1+ exponent-marker))))
           (exponent-digits
             (and exponent-text
                  (if (and (> (length exponent-text) 0)
                           (find (char exponent-text 0) "+-"))
                      (subseq exponent-text 1)
                      exponent-text)))
           (digits (concatenate 'string
                                (subseq text cursor integer-end)
                                (subseq text fraction-start mantissa-end))))
      (unless (and (or (> integer-count 0) (> fraction-count 0))
                   (or (= integer-count 0)
                       (every #'%process-search-ascii-digit-p
                              (subseq text cursor integer-end)))
                   (or (= fraction-count 0)
                       (every #'%process-search-ascii-digit-p
                              (subseq text fraction-start mantissa-end)))
                   (or (null decimal-point)
                       (null (position #\. text
                                       :start (1+ decimal-point)
                                       :end mantissa-end)))
                   (or (null exponent-marker)
                       (and (> (length exponent-digits) 0)
                            (every #'%process-search-ascii-digit-p
                                   exponent-digits)
                            (null (position-if
                                   (lambda (character) (find character "eE"))
                                   text :start (1+ exponent-marker))))))
        (%signal-invalid-process-search-query state token))
      (%process-search-decimal-value
       (char= (char text 0) #\-)
       digits
       (- (if exponent-text (parse-integer exponent-text) 0) fraction-count)))))
(defun %parse-process-search-number (state token)
  "Return the double float or :NAN that TOKEN spells, as Rust reads an f64."
  (or (%process-search-special-number (%process-search-token-value token))
      (%parse-process-search-decimal state token)))

(defparameter *process-search-byte-units*
  '(("b" . 1d0)
    ("kb" . 1d3)
    ("kib" . 1024d0)
    ("mb" . 1d6)
    ("mib" . 1048576d0)
    ("gb" . 1d9)
    ("gib" . 1073741824d0)
    ("tb" . 1d12)
    ("tib" . 1099511627776d0)))
(defun %process-search-byte-unit (token)
  (and token
       (member (%process-search-token-type token) '(:word) :test #'eq)
       (cdr (assoc (%process-search-token-value token)
                   *process-search-byte-units*
                   :test #'string-equal))))
(defun %signal-missing-process-search-comparison (state field-token next-token)
  (if next-token
      (%signal-invalid-process-search-query state field-token)
      (%signal-process-search-token-error
       state field-token "Missing argument for search prefix")))
(defun %require-process-search-value (state value-token)
  "Signal an error unless VALUE-TOKEN is a word that follows a comparison."
  (case (%process-search-token-type value-token)
    (:word)
    ((nil) (%signal-process-search-token-error state nil "Missing value"))
    (otherwise (%signal-invalid-process-search-query state value-token))))
(defun %parse-process-search-numeric-field
    (state field field-token tokens position)
  (multiple-value-bind (operator operator-length)
      (%process-search-comparison tokens position)
    (unless operator
      (%signal-missing-process-search-comparison
       state field-token (%process-search-token tokens position)))
    (let* ((value-position (+ position operator-length))
           (value-token (%process-search-token tokens value-position)))
      (%require-process-search-value state value-token)
      (let ((value (%parse-process-search-number state value-token))
            (next-position (1+ value-position)))
        (when (member field
                      '(:memory-bytes :read-per-second :write-per-second
                        :total-read :total-write :gpu-memory-bytes)
                      :test #'eq)
          (let* ((unit-token (%process-search-token tokens next-position))
                 (multiplier (%process-search-byte-unit unit-token)))
            (when multiplier
              (setf value (%process-search-scaled-number value multiplier))
              (incf next-position))))
        (values (list :compare field operator value) next-position)))))
(defparameter *process-search-duration-units*
  '((1 "nanos" "nsec" "ns")
    (1000 "usec" "us" "µs")
    (1000000 "millis" "msec" "ms")
    (1000000000 "seconds" "second" "secs" "sec" "s")
    (60000000000 "minutes" "minute" "min" "mins" "m")
    (3600000000000 "hours" "hour" "hr" "hrs" "h")
    (86400000000000 "days" "day" "d")
    (604800000000000 "weeks" "week" "wk" "wks" "w")
    (2630016000000000 "months" "month" "M")
    (31557600000000000 "years" "year" "yr" "yrs" "y"))
  "Nanoseconds and names of each unit that humantime 2.3.0 reads.")
(defun %process-search-duration-unit-character-p (character)
  (or (char<= #\a character #\z)
      (char<= #\A character #\Z)
      (char= character #\µ)))
(defun %process-search-duration-integer (digits)
  "Return the value of DIGITS, or NIL when it does not fit in 64 bits."
  (let ((significant (string-left-trim "0" digits)))
    (when (<= (length significant) 20)
      (let ((value (if (string= significant "") 0 (parse-integer significant))))
        (and (< value (expt 2 64)) value)))))
(defun %process-search-duration-part (numerator denominator unit tick)
  "Return NUMERATOR/DENOMINATOR of UNIT in nanoseconds, or NIL when unsupported.
The result must be a whole number of TICK, and 64 bits must hold its dividend."
  (let ((dividend (* numerator (floor unit tick))))
    (and (< dividend (expt 2 64))
         (zerop (mod dividend denominator))
         (* tick (floor dividend denominator)))))
(defun %process-search-duration-nanoseconds (integer fraction unit)
  "Return the nanoseconds of the digits INTEGER.FRACTION of UNIT, or NIL."
  (let* ((second 1000000000)
         (whole (%process-search-duration-integer integer))
         (numerator (%process-search-duration-integer fraction))
         (denominator (expt 10 (length fraction)))
         (whole-part
           (and whole
                (%process-search-duration-part
                 whole 1 unit (if (>= unit second) second 1))))
         (fraction-part
           (cond ((string= fraction "") 0)
                 ((or (= unit 1) (null numerator) (>= denominator (expt 2 64)))
                  nil)
                 (t (%process-search-duration-part
                     numerator denominator unit
                     (if (>= unit (* 3600 second)) second 1))))))
    (and whole-part fraction-part (+ whole-part fraction-part))))
(defun %parse-process-search-duration (state token)
  "Return the seconds TOKEN names, read by the rules of humantime 2.3.0."
  (let* ((text (%process-search-token-value token))
         (length (length text))
         (cursor 0)
         (total 0))
    (labels ((fail (control &rest arguments)
               (%signal-process-search-token-error
                state token (apply #'format nil control arguments)))
             (fail-at (problem position)
               (fail "~A at ~D" problem
                     (length (sb-ext:string-to-octets
                              text :end position :external-format :utf-8))))
             (fail-range ()
               (fail "number is too large or cannot be represented without ~
                      a lack of precision (values below 1ns are not supported)"))
             (take (predicate)
               (let ((start cursor))
                 (setf cursor (or (position-if-not predicate text :start start)
                                  length))
                 (subseq text start cursor)))
             (take-fraction ()
               (if (and (< cursor length) (char= (char text cursor) #\.))
                   (let ((point cursor))
                     (incf cursor)
                     (let ((digits (take #'%process-search-ascii-digit-p)))
                       (when (string= digits "")
                         (fail-at "invalid character" point))
                       digits))
                   ""))
             (take-unit ()
               (let ((unit (take #'%process-search-duration-unit-character-p)))
                 (when (and (< cursor length)
                            (not (%process-search-ascii-digit-p
                                  (char text cursor))))
                   (fail-at "invalid character" cursor))
                 unit)))
      (when (zerop length)
        (fail "value was empty"))
      (when (string= text "0")
        (return-from %parse-process-search-duration 0d0))
      (loop while (< cursor length)
            do (let ((integer (take #'%process-search-ascii-digit-p)))
                 (when (string= integer "")
                   (fail-at "expected number" cursor))
                 (let* ((whole (or (%process-search-duration-integer integer)
                                   (fail-range)))
                        (fraction (take-fraction))
                        (name (take-unit))
                        (unit (first (find-if (lambda (names)
                                                (member name names
                                                        :test #'string=))
                                              *process-search-duration-units*
                                              :key #'rest))))
                   (cond
                     ((string= name "")
                      (fail "time unit needed, for example ~Dsec or ~:*~Dms"
                            whole))
                     ((null unit)
                      (fail "unknown time unit ~S, supported units: ns, us/µs, ~
                             ms, sec, min, hours, days, weeks, months, years ~
                             (and few variations)"
                            name)))
                   (incf total (or (%process-search-duration-nanoseconds
                                    integer fraction unit)
                                   (fail-range)))
                   (when (>= total (* (expt 2 64) 1000000000))
                     (fail-range)))))
      (coerce (/ total 1000000000) 'double-float))))
(defun %make-process-search-parser (state)
  (cl-parser-kit:make-parser
   :name :process-search
   :fn (lambda (tokens position)
         (handler-case
             (multiple-value-bind (ast next)
                 (%parse-process-search-sequence state tokens position 0 nil nil)
               (values t ast next nil))
           (process-search-query-error (condition)
             (setf (process-search-parser-state-problem state) condition)
             (let* ((offset
                      (process-search-query-error-start-offset condition))
                    (token-index
                      (%process-search-token-index-at tokens offset))
                    (token (%process-search-token tokens token-index)))
               (values
                nil
                nil
                token-index
                (cl-parser-kit:make-parse-failure
                 :position token-index
                 :expected :process-search-expression
                 :actual (and token
                              (cl-parser-kit:token-type token))))))))))
(defun parse-process-search (query)
  (let* ((tokens (%scan-process-search query))
         (state (%process-search-parser-state query)))
    (multiple-value-bind (success-p ast position failure)
        (cl-parser-kit:parse-all
         (%make-process-search-parser state)
         tokens)
      (if success-p
          (values ast (process-search-parser-state-spans state))
          (let ((problem (process-search-parser-state-problem state)))
            (if problem
                (error problem)
                (let* ((failure-position
                         (if failure
                             (cl-parser-kit:parse-failure-position failure)
                             position))
                       (token (%process-search-token tokens failure-position))
                       (start (if token
                                  (cl-parser-kit:token-start token)
                                  (length query)))
                       (end (if token
                                (cl-parser-kit:token-end token)
                                (length query))))
                  (%signal-process-search-error
                   start end "Invalid query"))))))))
(defun %parse-process-search-time-field
    (state field field-token tokens position)
  (multiple-value-bind (operator operator-length)
      (%process-search-comparison tokens position)
    (unless operator
      (%signal-missing-process-search-comparison
       state field-token (%process-search-token tokens position)))
    (let* ((value-position (+ position operator-length))
           (value-token (%process-search-token tokens value-position)))
      (unless (member (%process-search-token-type value-token) '(nil :word) :test #'eq)
        (%signal-process-search-token-error
         state value-token "expected number at 0"))
      (%require-process-search-value state value-token)
      (values (list :compare field operator
                    (%parse-process-search-duration state value-token))
              (1+ value-position)))))
