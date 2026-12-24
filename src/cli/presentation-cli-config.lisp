(in-package #:ntop.cli)

(defparameter *missing-option-value*
  (gensym "MISSING"))

(defparameter *boolean-config-bindings*
  '(("autohide_time" . :auto-hide-time-p) ("basic" . :basic-p)
    ("disable_click" . :disable-click-p)
    ("disable_keys" . :disable-keys-p)
    ("dot_marker" . :dot-marker-p)
    ("expanded" . :expanded-p)
    ("hide_time" . :hide-time-p)
    ("show_table_scroll_position" . :show-table-scroll-position-p)
    ("case_sensitive" . :process-case-sensitive-p)
    ("current_usage" . :current-usage-p)
    ("disable_advanced_kill" . :disable-advanced-kill-p)
    ("read_only" . :read-only-p)
    ("hide_k_threads" . :process-hide-kernel-threads-p)
    ("get_threads" . :process-get-threads-p)
    ("group_processes" . :process-default-grouped-p)
    ("process_memory_as_value" . :process-default-memory-value-p)
    ("process_command" . :process-show-command-p)
    ("regex" . :process-regex-p)
    ("tree" . :process-default-tree-p)
    ("tree_collapse" . :process-tree-collapse-p)
    ("unnormalized_cpu" . :unnormalized-cpu-p)
    ("whole_word" . :process-whole-word-p)
    ("cpu_left_legend" . :cpu-left-legend-p)
    ("hide_avg_cpu" . :hide-average-cpu-p)
    ("enable_cache_memory" . :enable-cache-memory-p)
    ("short_gpu_names" . :short-gpu-names-p)
    ("network_use_binary_prefix" . :binary-prefix-p)
    ("network_use_log" . :network-use-log-p)
    ("use_old_network_legend" . :network-use-old-legend-p)
    ("show_packets" . :network-show-packets-p)
    ("network_start_zeroed" . :network-start-zeroed-p)
    ("battery" . :battery-p)
    ("disable_gpu" . :disable-gpu-p)))

(defun %option-value (invocation entry)
  (cl-cli:option-value invocation
                       (intern
                        (string-upcase (ntop.app.domain:parity-flag-snake-case entry))
                        :keyword)
                       *missing-option-value*))

(defun %provided-p (invocation entry)
  (not (eq (%option-value invocation entry) *missing-option-value*)))

(defun %flag-by-name (name)
  (find name
        (%flag-records)
        :key
        #'ntop.app.domain:parity-flag-snake-case
        :test
        #'string=))

(defun %provided-name-p (invocation name)
  (let ((entry (%flag-by-name name)))
    (and entry (%provided-p invocation entry))))

(defun %column-sort-key (value invocation)
  (when (string-equal value "swap")
    (return-from %column-sort-key :swap))
  (let* ((columns
          (remove-if-not
           (lambda (entry)
             (and (eq (ntop.app.domain:parity-entry-kind entry) :column)
                  (member value
                          (ntop.app.domain:parity-column-aliases entry)
                          :test
                          #'string-equal)))
           (ntop.app.domain:btm-parity-catalog)))
         (memory-as-value (%provided-name-p invocation "process_memory_as_value"))
         (column
          (if (and (member value '("mem" "mem%" "memory" "memory%") :test #'string-equal)
                   (> (length columns) 1))
              (find
               (if memory-as-value
                   "MemValue"
                   "MemPercent")
               columns
               :key
               #'ntop.app.domain:parity-column-field
               :test
               #'string=)
              (first columns))))
    (when column
      (let ((field (ntop.app.domain:parity-column-field column)))
        (cond
          ((string= field "CpuPercent") :cpu-percent)
          ((member field '("MemValue" "MemPercent") :test #'string=) :memory)
          ((string= field "VirtualMem") :virtual-memory-bytes)
          ((string= field "Pid") :pid)
          ((string= field "Count") :count)
          ((string= field "Name") :name)
          ((string= field "Command") :command)
          ((string= field "ReadPerSecond") :read-bytes-per-second)
          ((string= field "WritePerSecond") :write-bytes-per-second)
          ((string= field "TotalRead") :total-read-bytes)
          ((string= field "TotalWrite") :total-write-bytes)
          ((string= field "State") :state)
          ((string= field "User") :user)
          ((string= field "Time") :runtime-seconds)
          ((string= field "Nice") :nice)
          ((string= field "Priority") :priority)
          ((member field '("GpuMemValue" "GpuMemPercent") :test #'string=) :gpu-memory)
          ((string= field "GpuUtilPercent") :gpu-usage-percent))))))

(defparameter *duration-units*
  '(("nanos" . 1) ("nsec" . 1) ("ns" . 1)
    ("usec" . 1000) ("us" . 1000) ("µs" . 1000)
    ("millis" . 1000000) ("msec" . 1000000) ("ms" . 1000000)
    ("seconds" . 1000000000) ("second" . 1000000000) ("secs" . 1000000000)
    ("sec" . 1000000000) ("s" . 1000000000)
    ("minutes" . 60000000000) ("minute" . 60000000000) ("mins" . 60000000000)
    ("min" . 60000000000) ("m" . 60000000000)
    ("hours" . 3600000000000) ("hour" . 3600000000000) ("hrs" . 3600000000000)
    ("hr" . 3600000000000) ("h" . 3600000000000)
    ("days" . 86400000000000) ("day" . 86400000000000) ("d" . 86400000000000)
    ("weeks" . 604800000000000) ("week" . 604800000000000)
    ("wks" . 604800000000000) ("wk" . 604800000000000) ("w" . 604800000000000)
    ("months" . 2630016000000000) ("month" . 2630016000000000)
    ("M" . 2630016000000000)
    ("years" . 31557600000000000) ("year" . 31557600000000000)
    ("yrs" . 31557600000000000) ("yr" . 31557600000000000)
    ("y" . 31557600000000000))
  "Nanoseconds in each unit that btm reads.")

(defun %ascii-digit-p (character)
  (char<= #\0 character #\9))

(defun %scan (text position predicate)
  (or (position-if-not predicate text :start position) (length text)))

(defun %blank-p (character)
  (sb-unicode:whitespace-p character))

(defun %duration-component (text start)
  "Return the nanoseconds of the component at START and the position after it."
  (let* ((unit-start (%scan text start
                            (lambda (character)
                              (or (%ascii-digit-p character) (%blank-p character)))))
         (digits (remove-if #'%blank-p (subseq text start unit-start)))
         (unit-end (%scan text unit-start #'alpha-char-p))
         (unit (assoc (subseq text unit-start unit-end) *duration-units*
                      :test #'string=)))
    (when (and unit (plusp (length digits)))
      (let* ((number (parse-integer digits))
             (nanoseconds (* number (cdr unit))))
        (when (or (<= 1000000000 (cdr unit)) (<= nanoseconds *largest-btm-integer*))
          (values nanoseconds (%scan text unit-end #'%blank-p)))))))

(defun %plain-milliseconds (text)
  (let ((start (if (and (plusp (length text)) (char= #\+ (char text 0))) 1 0)))
    (when (and (< start (length text))
               (= (length text) (%scan text start #'%ascii-digit-p)))
      (parse-integer text :start start))))

(defun %duration-nanoseconds (text)
  (let ((position (%scan text 0 #'%blank-p))
        (total nil))
    (loop while (< position (length text))
          do (multiple-value-bind (nanoseconds next) (%duration-component text position)
               (unless nanoseconds
                 (return-from %duration-nanoseconds nil))
               (setf total (+ (or total 0) nanoseconds)
                     position next)))
    total))

(defun %parse-duration-ms (text)
  "Return the whole milliseconds in TEXT, or NIL for a value that btm rejects."
  (when (stringp text)
    (let* ((nanoseconds (%duration-nanoseconds text))
           (milliseconds (if nanoseconds
                             (floor nanoseconds 1000000)
                             (%plain-milliseconds text))))
      (when (and milliseconds (<= milliseconds *largest-btm-integer*))
        milliseconds))))

(defun %duration-minimum-ms (name)
  (cond
    ((string= name "default_time_value") 30000)
    ((string= name "rate") 250)
    ((string= name "retention") 0)
    ((string= name "time_delta") 1000)))

(defun %duration-config-binding (name value)
  (let* ((milliseconds (%parse-duration-ms value))
         (minimum (%duration-minimum-ms name)))
    (when (or (null milliseconds) (< milliseconds minimum))
      (return-from %duration-config-binding
        (values nil nil 1)))
    (values
     (cond
       ((string= name "rate") :rate-ms)
       ((string= name "retention") :retention-seconds)
       ((string= name "default_time_value") :time-window-seconds)
       (t :zoom-window-seconds))
     (cond
       ((string= name "rate") milliseconds)
       ((string= name "retention") (/ (max 1 milliseconds) 1000))
       (t (/ milliseconds 1000)))
     0)))

(defun %widget-type-value (value)
  (cond
    ((string-equal value "cpu") :cpu)
    ((member value '("mem" "memory") :test #'string-equal) :memory)
    ((member value '("net" "network") :test #'string-equal) :network)
    ((member value '("proc" "process" "processes") :test #'string-equal) :process)
    ((member value '("temp" "temperature") :test #'string-equal) :temperature)
    ((string-equal value "disk") :disks)
    ((member value '("batt" "battery") :test #'string-equal) :battery)))

(defun %temperature-value (invocation)
  (let ((selected
         (loop for name in '("celsius" "fahrenheit" "kelvin")
               when (%provided-name-p invocation name)
                 collect name)))
    (when (> (length selected) 1)
      (return-from %temperature-value
        (values nil 2)))
    (values
     (cond
       ((equal (first selected) "fahrenheit") :fahrenheit)
       ((equal (first selected) "kelvin") :kelvin)
       (selected :celsius))
     0)))

(defun %blank-config-file-p (path)
  (handler-case
      (with-open-file (stream (sb-ext:parse-native-namestring path)
                              :element-type '(unsigned-byte 8))
        (loop for byte = (read-byte stream nil nil)
              while byte
              always (member byte '(9 10 13 32))))
    ((or file-error stream-error) () nil)))

(defun %config-binding (name value invocation)
  (let ((boolean-binding (assoc name *boolean-config-bindings* :test #'string=)))
    (when boolean-binding
      (return-from %config-binding
        (values (cdr boolean-binding) value 0))))
  (cond
    ((member name '("default_time_value" "rate" "retention" "time_delta") :test #'string=)
     (%duration-config-binding name value))
    ((string= name "default_widget_count") (values :default-widget-count value 0))
    ((string= name "default_widget_type")
     (values :default-widget-type (%widget-type-value value) 0))
    ((string= name "process_default_sort")
     (let ((sort-key (%column-sort-key value invocation)))
       (values :process-sort-column sort-key (if sort-key 0 1))))
    ((string= name "default_cpu_entry")
     (values :default-cpu-entry
             (if (member value '("avg" "average") :test #'string-equal)
                 :average
                 :all)
             0))
    ((member name '("memory_legend" "network_legend") :test #'string=)
     (values
      (if (string= name "memory_legend")
          :memory-legend-position
          :network-legend-position)
      (intern (string-upcase value) :keyword)
      0))
    ((string= name "network_use_bytes") (values :data-unit :byte 0))
    ((member name '("celsius" "fahrenheit" "kelvin") :test #'string=)
     (multiple-value-bind (unit status) (%temperature-value invocation)
       (values :temperature-unit unit status)))
    ((string= name "theme") (values :theme (intern (string-upcase value) :keyword) 0))
    ((string= name "config_location")
     (values nil nil (if (%blank-config-file-p value) 0 2)))
    (t (values nil nil 0))))

(defun %config-from-invocation (invocation)
  (when
      (and (%provided-name-p invocation "hide_k_threads")
           (not (member :linux *features*)))
    (return-from %config-from-invocation
      (values nil 2)))
  (when
      (and (%provided-name-p invocation "default_widget_count")
           (not (%provided-name-p invocation "default_widget_type")))
    (return-from %config-from-invocation
      (values nil 2)))
  (multiple-value-bind (temperature status) (%temperature-value invocation)
    (declare (ignore temperature))
    (when (/= status 0)
      (return-from %config-from-invocation
        (values nil status))))
  (let ((initargs nil))
    (dolist (entry (%flag-records))
      (when (%provided-p invocation entry)
        (multiple-value-bind (key value code)
            (%config-binding (ntop.app.domain:parity-flag-snake-case entry)
                             (%option-value invocation entry)
                             invocation)
          (unless (zerop code)
            (return-from %config-from-invocation
              (values nil code)))
          (when key
            (setf initargs (append initargs (list key value)))))))
    (when (%provided-name-p invocation "process_default_sort")
      (setf initargs (append initargs (list :process-sort-order nil))))
    (values (apply #'ntop.shared.application:make-application-config initargs) 0)))
