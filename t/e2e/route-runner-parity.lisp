(in-package #:ntop.e2e)
(defun %route-process-search-open-state-p (text initial-text)
  (flet ((controls-visible-p (screen-text)
           (and screen-text
                (every (lambda (label) (search label screen-text))
                       (list "Case" "Whole" "Regex")))))
    (and (controls-visible-p text)
         (search "> " text)
         (not (and (controls-visible-p initial-text)
                   (search "> " initial-text))))))
(defun %route-help-search-open-state-p (text)
  (and text
       (not
        (null
         (or (search "Search:   Type to search, Esc to close" text :test #'char-equal)
             (search "Search: |" text))))))

(defun %route-context-stage-state-p (step before-grid grid)
  (let ((input (getf step :input))
        (text (and grid (%route-grid-text grid)))
        (before-text (and before-grid (%route-grid-text before-grid))))
    (not
     (null
      (case (getf step :state)
        (:help (%route-help-open-state-p grid))
        (:help-search (%route-help-search-open-state-p text))
        (:process-search
         (%route-process-search-open-state-p text before-text))
        (:help-search-query (%route-help-search-query-visible-p grid input))
        (:process-search-query (%route-search-token-visible-p input grid))
        (:help-section
         (%route-help-section-transition-p (list :input input)
                                           before-grid grid))
        (:expanded-widget
         (%route-expanded-widget-transition-p before-grid grid))
        (otherwise nil))))))

(defun %route-help-open-state-p (grid)
  (let ((text (and grid (%route-grid-text grid))))
    (not (null (and text
                    (search "Help" text :test (function char-equal))
                    (%route-help-section-number grid))))))

(defun %route-extension-state-p (route subcase candidate)
  (let* ((action (route-action route)) (initial (getf candidate :initial-grid))
         (steps (getf candidate :action-grids))
         (projections (mapcar (function project-criterion-grid) steps)))
    (cond
      ((string= action "Cycle selected widget view")
       (let* ((context (or (getf subcase :context) ""))
              (count (if (string= context "Temperatures") 3 2))
              (start (project-criterion-grid initial)))
         (and (= (length steps) count)
              (criterion-projections-equal-p start (car (last projections)))
              (loop with previous = start
                    for projection in projections
                    always (prog1 (not (criterion-projections-equal-p previous projection))
                             (setf previous projection))))))
      ((string= action "Scroll history backward")
       (and (= (length steps) 1)
            (%route-grid-first-difference initial (first steps))))
      ((member action (quote ("Scroll history forward" "Return graph to current"))
               :test (function string=))
       (and (= (length steps) 2)
            (%route-grid-first-difference initial (first steps))
            (%route-grid-first-difference (first steps) (second steps))
            (criterion-projections-equal-p
             (project-criterion-grid initial) (car (last projections)))))
      (t t))))
(defun %route-basic-memory-text (grid)
  "Return the row of GRID that holds the RAM gauge of the basic layout."
  (and grid
       (loop for row below (grid-height grid)
             for text = (criterion-row-text grid row)
             when (search "RAM[" text)
               return text)))

(defun %route-action-state-default-p (route mode subcase side side-name)
  (let* ((action (route-action route))
         (before (getf side :initial-projection)) (after (getf side :projection))
         (grid (getf side :grid)) (initial (getf side :initial-grid))
         (text (and grid (%route-grid-text grid)))
         (initial-text (and initial (%route-grid-text initial)))
         (changed (and before after (not (criterion-projections-equal-p before after))))
         (stable (and before after (criterion-projections-equal-p before after))))
    (cond
     ((eq (route-kind route) :extension)
      (or (and (string= mode "btm-self")
               (not (route-comparable-p route)))
          (%route-extension-state-p route subcase side)))
     ((and (eq (route-kind route) :key)
           (string= action "Documented horizontal movement"))
      (if (string= mode "btm-self") stable
        (if (eq side-name :candidate) changed stable)))
     ((eq (route-kind route) :search-field)
      (%route-search-token-visible-p (getf subcase :input) grid))
     ((eq (route-kind route) :column)
      (if (%route-widget-no-data-p grid "Processes")
          :manual
        (and (%route-column-visible-p route initial)
             (%route-column-visible-p route grid))))
     ((eq (route-kind route) :key)
      (let ((headers (%route-grid-headers grid)) (old (%route-grid-headers initial)))
        (cond
         ((string= action "Open help")
          (and text (eql (%route-help-section-number grid) 1)
               (not (eql (%route-help-section-number initial) 1))))
         ((string= action "Open help search")
          (%route-help-search-open-state-p text))
         ((string= action "Open process search")
          (%route-process-search-open-state-p text initial-text))
         ((string= action "Enter search text")
          (if (string-equal (or (getf subcase :context) "") "help search")
              (and initial-text
                   (search "Search:" initial-text)
                   text
                   (search (format nil "Search: ~a"
                                   (%route-search-query
                                    (%route-key-input (getf subcase :input))))
                           text))
            (and initial-text
                 (search "> " initial-text)
                 (%route-search-token-visible-p
                  (%route-key-input (getf subcase :input)) grid))))
         ((string= action "Open process sort list")
          (and initial-text text
               (not (search "Sort By" initial-text :test (function char-equal)))
               (search "Sort By" text :test (function char-equal))))
         ((string= action "Toggle process command display")
          (if (or (%route-widget-no-data-p initial "Processes")
                  (%route-widget-no-data-p grid "Processes"))
              :manual
            (and (some (lambda (row) (search "Name(n)" row)) old)
                 (notany (lambda (row) (search "Name(n)" row)) headers)
                 (some (lambda (row) (search "Command(n)" row)) headers))))
         ((and (string= action "Toggle memory values")
               (string-equal (or (getf subcase :context) "") "basic memory"))
          (let ((before (%route-basic-memory-text initial))
                (after (%route-basic-memory-text grid)))
            (and before after
                 (search "iB/" before)
                 (not (search "iB/" after))
                 (search "%" after))))
         ((string= action "Toggle memory values")
          (if (or (%route-widget-no-data-p initial "Processes")
                  (%route-widget-no-data-p grid "Processes"))
              :manual
            (or (and (some (lambda (row) (search "Mem%(m)" row)) old)
                     (some (lambda (row) (search "Mem(m)" row)) headers))
                (and (some (lambda (row) (search "Mem(m)" row)) old)
                     (some (lambda (row) (search "Mem%(m)" row)) headers)))))
         ((and (string= action "Toggle kernel threads")
               (not (member :linux *features*)))
          (if (or (%route-widget-no-data-p initial "Processes")
                  (%route-widget-no-data-p grid "Processes"))
              :manual
            (and stable headers)))
         (t
          (cond
           ((member action (list "Zoom graph in" "Zoom graph out" "Reset graph zoom")
                    :test (function string=))
            (%route-graph-window-transition-p
             (list :gesture
                   (if (string= action "Zoom graph in") "wheel-up" "wheel-down"))
             initial grid))
           ((string= action "Select help section")
            (%route-help-section-transition-p subcase initial grid))
           (t
            (%route-key-context-state route subcase initial grid stable)))))))
     ((eq (route-kind route) :mouse)
      (cond
       ((member action
                (quote ("Ignore other buttons" "Ignore pointer motion"))
                :test (function string=))
        stable)
       ((and (string= (route-id route) "mouse-78")
             (%route-widget-no-data-p initial "Processes")
             (%route-widget-no-data-p grid "Processes"))
        :manual)
       ((member (route-id route) (quote ("mouse-75" "mouse-76"))
                :test (function string=))
        :manual)
       ((and (string-equal (or (getf subcase :context) "") "help")
             (member (getf subcase :gesture)
                     (quote ("wheel-up" "wheel-down"))
                     :test (function string=)))
        (%route-help-section-transition-p subcase initial grid))
       ((%route-mouse-target-unavailable-p subcase initial) :manual)
       (t
        (if (and (string-equal (or (getf subcase :context) "") "graphs")
                 (member (getf subcase :gesture)
                         (quote ("wheel-up" "wheel-down"))
                         :test (function string=)))
            (%route-graph-window-transition-p subcase initial grid)
          (if (and (member (route-id route) (quote ("mouse-79" "mouse-81"))
                           :test (function string=))
                   (not changed))
              :manual
            changed)))))
     ((and (eq (route-kind route) :flag)
           (member (ntop.app.domain:parity-flag-snake-case (route-entry route))
                   '("disable_keys" "disable_click" "free_arc") :test #'string=))
      stable)
     ((or (and (eq (route-kind route) :flag)
               (string= (ntop.app.domain:parity-flag-snake-case (route-entry route))
                        "basic"))
          (and (eq (route-kind route) :additional)
               (string= (route-id route) "basic-mode")))
      (and (%route-basic-mode-visible-p initial)
           (%route-basic-mode-visible-p grid)))
     ((eq (route-kind route) :flag)
      (and grid (getf side :projection) (getf side :evidence)))
     (t nil))))

(defun %route-action-state-p (route mode subcase side side-name)
  (let ((state
          (if (getf subcase :probe)
              (%route-observer-state-p route mode subcase side side-name)
            (%route-action-state-default-p route mode subcase side side-name))))
    (if (eq state :manual) nil state)))

(defun %route-basic-mode-visible-p (grid)
  (let ((text (and grid (%route-grid-text grid))))
    (and text
         (every (lambda (label) (search label text :test #'char-equal))
                '("RAM" "RX:" "TX:" "Total RX:" "Total TX:"
                        "Disks" "Temperature"))
         (null (%route-grid-headers grid)))))
(defun %route-content-check (route subcase side)
  (case (route-kind route)
    (:column
     (multiple-value-bind (passed expected-p)
         (%route-column-visible-p route (getf side :grid))
       (values passed
               (format nil "column header ~s was ~a"
                       (ntop.app.domain:parity-column-header (route-entry route))
                       (if expected-p "present" "absent")))))
    (:search-field
     (let ((visible-p (%route-search-token-visible-p
                       (getf subcase :input) (getf side :grid))))
       (values visible-p
               (format nil "search query for ~s was ~a" (getf subcase :input)
                       (if visible-p "accepted without syntax error"
                           "not visible or rejected")))))
    (:additional
     (if (string= (route-id route) "basic-mode")
         (values (%route-basic-mode-visible-p (getf side :grid))
                 "basic mode shows RAM, RX/TX totals, Disks, Temperature")
         (values t "")))
    (otherwise (values t ""))))
(defun %route-pair-evidence (reference candidate)
  (remove nil
          (mapcar (lambda (side)
                    (let ((path (getf side :evidence)))
                      (when path
                        (if (pathnamep path) (namestring path) path))))
                  (list reference candidate))))
(defun %route-paired-result (description expected passed actual cause difference
                             reference candidate)
  (list :passed passed
        :classification
        (unless passed
          (cond (difference :semantic-mismatch)
                ((and (member :passed candidate)
                      (not (getf candidate :passed))
                      (or (not (member :passed reference))
                          (getf reference :passed)))
                 :candidate-failure)
                (t :assertion-failure)))
        :input description
        :expected expected
        :actual actual
        :cause cause
        :first-difference difference
        :evidence (%route-pair-evidence reference candidate)))

(defun %route-grid-first-difference (left right)
  (when (and left right)
    (loop for row below (min (grid-height left) (grid-height right))
          do (loop for column below (min (grid-width left) (grid-width right))
                   for left-cell = (grid-cell-at left row column)
                   for right-cell = (grid-cell-at right row column)
                   unless (and (char= (cell-character left-cell)
                                     (cell-character right-cell))
                               (equalp (cell-foreground left-cell)
                                       (cell-foreground right-cell))
                               (equalp (cell-background left-cell)
                                       (cell-background right-cell))
                               (eql (cell-bold-p left-cell)
                                    (cell-bold-p right-cell)))
                     do (return-from %route-grid-first-difference
                          (format nil "row ~d column ~d: reference ~s; candidate ~s"
                                  (1+ row) (1+ column)
                                  (list (cell-character left-cell)
                                        (cell-foreground left-cell)
                                        (cell-background left-cell)
                                        (cell-bold-p left-cell))
                                  (list (cell-character right-cell)
                                        (cell-foreground right-cell)
                                        (cell-background right-cell)
                                        (cell-bold-p right-cell))))))
    (unless (and (= (grid-height left) (grid-height right))
                 (= (grid-width left) (grid-width right)))
      (format nil "grid dimensions differ: ~d x ~d vs ~d x ~d"
              (grid-width left) (grid-height left)
              (grid-width right) (grid-height right)))))
(defun %route-grid-headers (grid)
  (loop for row below (grid-height grid)
        for text = (criterion-row-text grid row)
        when (criterion-process-header-row-p
              grid row (criterion-projection-frames grid))
          collect text))
(defun %route-column-visible-p (route grid)
  (let* ((entry (route-entry route))
         (header (ntop.app.domain:parity-column-header entry))
         (condition (ntop.app.domain:parity-column-condition entry))
         (headers (%route-grid-headers grid))
         (text (and grid (%route-grid-text grid)))
         (expected-p
           (notany (lambda (term) (search term condition :test #'char-equal))
                   '("optional" "gpu feature" "may hide after grouping"
                     "when not grouped"))))
    (values (and text headers (search "Processes" text :test #'char-equal)
                 (if expected-p
                     (some (lambda (row) (search header row)) headers)
                     (not (some (lambda (row) (search header row)) headers))))
            expected-p)))
(defun %route-search-token-visible-p (input grid)
  (let* ((query (%route-search-query input))
         (text (and grid (%route-grid-text grid)))
         (prompt (format nil "> ~a" query))
         (errors '("Invalid query" "Missing value"
                   "Missing argument for search prefix"
                   "Comparison not valid here"
                   "expected number at" "invalid character at" "value was empty"
                   "time unit needed" "unknown time unit"
                   "Missing closing quotation" "Missing closing parentheses"
                   "Missing opening parentheses" "No values within parentheses"
                   "`!` ")))
    (and text (search prompt text)
         (not (some (lambda (message)
                      (search message text :test #'char-equal))
                    errors)))))
(defun %route-marker-input (marker grid &optional route subcase rows columns)
  (if (eq marker :route-mouse-action)
      (%route-mouse-action-inputs route subcase grid rows columns)
    (let* ((frames (criterion-projection-frames grid))
           (point
             (case marker
               (:basic-mode-right-arrow
                (loop for row below (grid-height grid)
                      for column = (position (code-char 9658)
                                             (criterion-row-text grid row))
                      when column return (list column row)))
               ((:focus-cpu :focus-memory)
                (let ((target (if (eq marker :focus-cpu) "CPU" "Memory")))
                  (loop for (top bottom left right) in frames
                        when (search target (criterion-row-text grid top)
                                     :test (function char-equal))
                          return (list (floor (+ left right) 2)
                                       (floor (+ top bottom) 2))))))))
      (unless point (error "Could not locate safe route target ~s in the initial frame." marker))
      (format nil "~c[<0;~d;~dM" #\Escape (1+ (first point))
              (1+ (second point))))))
(defun %route-wait-owned-child (process timeout-seconds)
  (let ((deadline (+ (%now) (%seconds-to-ticks timeout-seconds))))
    (loop while (sb-ext:process-alive-p process)
          do (when (>= (%now) deadline)
               (error "Harness-owned child ~d did not exit."
                      (sb-ext:process-pid process)))
             (sleep 0.05d0))
    (sb-ext:process-exit-code process)))
(defun %route-substring-count (text needle)
  (loop with start = 0
        for position = (search needle text :start2 start)
        while position
        count t
        do (setf start (1+ position))))
