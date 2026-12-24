(in-package #:ntop.e2e.test)

(defun %route-context-test-grid (&rest lines)
  (let ((grid (ntop.e2e:make-terminal-grid :rows 12 :cols 80)))
    (loop for line in lines
          for row from 0
          do (criterion-test-write grid row 0 "0" line))
    grid))

(defun %route-context-test-frame-grid (full-screen-p)
  (let* ((rows 12)
         (columns 40)
         (right (if full-screen-p (1- columns) 19))
         (bottom (if full-screen-p (1- rows) 5))
         (grid (ntop.e2e:make-terminal-grid :rows rows :cols columns)))
    (criterion-test-write grid 0 0 "0" "┌")
    (criterion-test-write grid 0 right "0" "┐")
    (criterion-test-write grid bottom 0 "0" "└")
    (criterion-test-write grid bottom right "0" "┘")
    grid))

(cl-weave:describe
 "route context input decomposition"
 (cl-weave:it
  "waits for help, help search, and query states separately"
  (cl-weave:expect
   (mapcar (lambda (step)
             (list (getf step :input) (getf step :state)))
           (ntop.e2e::%route-context-input-steps "?/process" "help search"))
   :to-equal
   (list (list "?" :help)
         (list "/" :help-search)
         (list "process" :help-search-query)))
  (cl-weave:expect
   (mapcar (lambda (step)
             (list (getf step :input) (getf step :state)))
           (ntop.e2e::%route-context-input-steps "/btm" "process search"))
   :to-equal
   (list (list "/" :process-search)
         (list "btm" :process-search-query)))
  (cl-weave:expect
   (mapcar (lambda (step)
             (list (getf step :input) (getf step :state)))
           (ntop.e2e::%route-context-input-steps "?9" "help"))
   :to-equal
   (list (list "?" :help)
         (list "9" :help-section)))
  (cl-weave:expect
   (mapcar (lambda (step)
             (list (getf step :input) (getf step :state)))
           (ntop.e2e::%route-context-input-steps "?/" "help search"))
   :to-equal
   (list (list "?" :help) (list "/" :help-search)))))

(cl-weave:describe
 "route context help and query states"
 (cl-weave:it
  "distinguishes help, help search, and help search results"
  (let* ((regular-help
           (%route-context-test-grid
            "Help" "│1 - General" "Type to search, Esc to close"))
         (search-prompt (%route-context-test-grid "Search: |"))
         (search-results
           (%route-context-test-grid "Search: process" "1 - Processes"))
         (search-without-results (%route-context-test-grid "Search: process")))
    (cl-weave:expect
     (ntop.e2e::%route-context-stage-state-p
      (list :state :help) nil regular-help)
     :to-be t)
    (cl-weave:expect
     (ntop.e2e::%route-context-stage-state-p
      (list :state :help-search) nil regular-help)
     :to-be nil)
    (cl-weave:expect
     (ntop.e2e::%route-help-search-open-state-p
      (ntop.e2e::%route-grid-text regular-help))
     :to-be nil)
    (cl-weave:expect
     (ntop.e2e::%route-context-stage-state-p
      (list :state :help-search) regular-help search-prompt)
     :to-be t)
    (cl-weave:expect
     (ntop.e2e::%route-context-stage-state-p
      (list :input "process" :state :help-search-query)
      search-prompt search-results)
     :to-be t)
    (cl-weave:expect
     (ntop.e2e::%route-context-stage-state-p
      (list :input "process" :state :help-search-query)
      search-prompt search-without-results)
     :to-be nil)))
 (cl-weave:it
  "waits for process search and the entered process query"
  (let* ((initial (%route-context-test-grid "Processes"))
         (search-prompt (%route-context-test-grid "Case Whole Regex > "))
         (search-query (%route-context-test-grid "> btm")))
    (cl-weave:expect
     (ntop.e2e::%route-context-stage-state-p
      (list :state :process-search) initial search-prompt)
     :to-be t)
    (cl-weave:expect
     (ntop.e2e::%route-context-stage-state-p
      (list :state :process-search) search-prompt search-prompt)
     :to-be nil)
    (cl-weave:expect
     (ntop.e2e::%route-context-stage-state-p
      (list :input "btm" :state :process-search-query)
      search-prompt search-query)
     :to-be t)
    (cl-weave:expect
     (ntop.e2e::%route-context-stage-state-p
      (list :input "btm" :state :process-search-query)
      search-prompt initial)
     :to-be nil))))

(cl-weave:describe
 "route context transitions"
 (cl-weave:it
  "waits for the requested help section and expanded widget"
  (let* ((help-before (%route-context-test-grid "Help" "│1 - General"))
         (help-after (%route-context-test-grid "Help" "│2 - Processes"))
         (expanded (%route-context-test-frame-grid t))
         (dashboard (%route-context-test-frame-grid nil)))
    (cl-weave:expect
     (ntop.e2e::%route-context-stage-state-p
      (list :input "2" :state :help-section) help-before help-after)
     :to-be t)
    (cl-weave:expect
     (ntop.e2e::%route-context-stage-state-p
      (list :input "2" :state :help-section) help-after help-after)
     :to-be nil)
    (cl-weave:expect
     (ntop.e2e::%route-context-stage-state-p
      (list :input "e" :state :expanded-widget) dashboard expanded)
     :to-be t)
    (cl-weave:expect
     (ntop.e2e::%route-context-stage-state-p
      (list :input "e" :state :expanded-widget) expanded expanded)
     :to-be nil)))
 (cl-weave:it
  "recognizes help section one without depending on its title"
  (let* ((route (ntop.e2e::make-route-case
                 :id "open-help" :kind :key :action "Open help"))
         (dashboard (%route-context-test-grid "Processes"))
         (section-one (%route-context-test-grid "Help" "│1 - Overview")))
    (cl-weave:expect
     (ntop.e2e::%route-action-state-default-p
      route "btm" nil (list :grid section-one :initial-grid dashboard)
      :reference)
     :to-be t)
    (cl-weave:expect
     (ntop.e2e::%route-action-state-default-p
      route "btm" nil (list :grid section-one :initial-grid section-one)
      :reference)
     :to-be nil))))

(cl-weave:describe
 "Escape from an expanded widget"
 (cl-weave:it
  "observes the hint leaving on the expanded-widget subcase of Escape"
  (let* ((route
          (find "key-36" (ntop.e2e::route-catalog)
                :key (function ntop.e2e::route-id)
                :test (function string=)))
         (subcases (ntop.e2e::%route-subcases-expanded route))
         (subcase (nth 4 subcases))
         (expanded (ntop.e2e:make-terminal-grid :rows 12 :cols 40))
         (restored (ntop.e2e:make-terminal-grid :rows 12 :cols 40)))
    (ntop.e2e.test::criterion-test-write expanded 0 2 "0" "Esc to go back")
    (ntop.e2e.test::criterion-test-write restored 0 2 "0" "CPU Memory Network")
    (cl-weave:expect
     (mapcar (lambda (entry)
               (list (getf entry :context)
                     (getf entry :probe)
                     (getf entry :modal-action)))
             (nthcdr 4 subcases))
     :to-equal
     (list (list "expanded widget" :modal :close)
           (list "help" :modal :close)))
    (cl-weave:expect
     (ntop.e2e::%route-observer-modal-p route subcase expanded restored)
     :to-be t)
    (cl-weave:expect
     (ntop.e2e::%route-observer-modal-p route subcase expanded expanded)
     :to-be nil))))

(cl-weave:describe
 "Completion of Escape from an expanded widget"
 (cl-weave:it
  "completes only when the expanded frame is replaced by drawn frames"
  (let* ((route
          (find "key-36" (ntop.e2e::route-catalog)
                :key (function ntop.e2e::route-id)
                :test (function string=)))
         (subcase (nth 4 (ntop.e2e::%route-subcases-expanded route)))
         (completion (getf subcase :observer-completion))
         (expanded (ntop.e2e:make-terminal-grid :rows 12 :cols 40))
         (dashboard (ntop.e2e:make-terminal-grid :rows 12 :cols 40))
         (blank (ntop.e2e:make-terminal-grid :rows 12 :cols 40)))
    (loop for (grid bottom right) in (list (list expanded 11 39)
                                           (list dashboard 5 19))
          do (ntop.e2e.test::criterion-test-write grid 0 0 "0" "┌")
             (ntop.e2e.test::criterion-test-write grid 0 right "0" "┐")
             (ntop.e2e.test::criterion-test-write grid bottom 0 "0" "└")
             (ntop.e2e.test::criterion-test-write grid bottom right "0" "┘"))
    (flet ((completed-p (before after)
             (ntop.e2e::%route-observer-completion-p
              completion subcase before after)))
      (cl-weave:expect (completed-p expanded dashboard) :to-be t)
      (cl-weave:expect (completed-p expanded expanded) :to-be nil)
      (cl-weave:expect (completed-p expanded blank) :to-be nil)
      (cl-weave:expect (completed-p dashboard dashboard) :to-be nil)))))

(cl-weave:describe
 "process readiness with a partly drawn header"
 (cl-weave:it
  "reads names up to the frame when no heading follows Name(n)"
  (multiple-value-bind (ready-p observed-heading)
      (ntop.e2e::%route-process-widget-ready-p
       (criterion-test-grid 12 50 "1234 sshd" "1;38;5;2;49" "PID Name(n)"))
    (cl-weave:expect ready-p :to-be t)
    (cl-weave:expect observed-heading :to-equal "Name(n)"))))

(cl-weave:describe
 "Escape observers on every key-36 modal"
 (cl-weave:it
  "judges each modal subcase of Escape by the modal leaving the screen"
  (let* ((route
          (find "key-36" (ntop.e2e::route-catalog)
                :key (function ntop.e2e::route-id)
                :test (function string=)))
         (subcases (ntop.e2e::%route-subcases-expanded route)))
    (cl-weave:expect
     (mapcar (lambda (index) (getf (nth index subcases) :modal-action))
             (list 0 1 2 5))
     :to-equal (list :close :close :close :close))
    (flet ((screen (&rest lines)
             (let ((grid (ntop.e2e:make-terminal-grid :rows 12 :cols 60)))
               (loop for line in lines
                     for row from 0
                     do (ntop.e2e.test::criterion-test-write grid row 0 "0" line))
               grid)))
      (let ((help (screen "Help    Esc to close" "1 - General"))
            (dashboard (screen "CPU Memory Network"))
            (blank (screen))
            (subcase (nth 5 subcases)))
        (cl-weave:expect
         (ntop.e2e::%route-observer-modal-p route subcase help dashboard)
         :to-be t)
        (cl-weave:expect
         (ntop.e2e::%route-observer-modal-p route subcase help help)
         :to-be nil)
        (cl-weave:expect
         (ntop.e2e::%route-observer-modal-p route subcase help blank)
         :to-be nil)
        (cl-weave:expect
         (ntop.e2e::%route-observer-modal-p route subcase dashboard dashboard)
         :to-be nil))))))

(cl-weave:describe
 "owned kill dialog readiness"
 (cl-weave:it
  "accepts a dialog that was drawn before the wait began"
  (let* ((symbol (find-symbol "%ROUTE-CAPTURE-FRAME" "NTOP.E2E"))
         (original (symbol-function symbol))
         (seen nil))
    (unwind-protect
         (progn
           (setf (symbol-function symbol)
                 (lambda (session prefix rows columns &rest options)
                   (declare (ignore session rows columns))
                   (setf seen (getf options :allow-unchanged-p))
                   (values prefix nil nil)))
           (ntop.e2e::%route-wait-owned-dialog nil #() 12 80 12345)
           (cl-weave:expect seen :to-be t))
      (setf (symbol-function symbol) original)))))

(defun %route-leftover-test-grid (&rest overlay)
  (apply #'%route-context-test-grid
         (append (list "┌ CPU ─┐" "┌ Memory ─┐" "┌ Network ─┐") overlay)))

(defun %route-close-dialog-side-passed (after)
  "Run the owned kill dialog side up to Escape and judge it against AFTER."
  (let* ((closed nil)
         (stubs
          (list
           (cons "%ROUTE-BASE-ARGUMENTS" (constantly nil))
           (cons "%ROUTE-PROCESS-DATA-REQUIRED-P" (constantly nil))
           (cons "LAUNCH-E2E-PROCESS"
                 (constantly (ntop.e2e::%make-e2e-session nil nil nil nil 0 0 1d0)))
           (cons "PTY-SEND-INPUT" (constantly nil))
           (cons "%ROUTE-CHILD-CAPTURE-FRAME"
                 (lambda (session raw &rest arguments)
                   (declare (ignore session arguments))
                   (values raw nil nil)))
           (cons "%ROUTE-WAIT-OWNED-MARKER-ROW"
                 (lambda (session raw &rest arguments)
                   (declare (ignore session arguments))
                   (values :ready "" raw)))
           (cons "%ROUTE-WAIT-OWNED-DIALOG"
                 (lambda (session raw &rest arguments)
                   (declare (ignore session arguments))
                   (values :ready "" raw)))
           (cons "%ROUTE-SEND-ACTION-INPUTS"
                 (lambda (session inputs raw &rest arguments)
                   (declare (ignore session inputs arguments))
                   (setf closed t)
                   (values t raw)))
           (cons "%ROUTE-GRID" (lambda (&rest arguments)
                                 (declare (ignore arguments))
                                 after))
           (cons "%ROUTE-OWNED-MARKER-ROW-P" (constantly t))
           (cons "%ROUTE-OWNED-DIALOG-PID-MATCHES-P"
                 (lambda (&rest arguments)
                   (declare (ignore arguments))
                   (not closed)))
           (cons "CLOSE-E2E-SESSION" (constantly nil))
           (cons "%ROUTE-WRITE-ANSI" (constantly "evidence"))))
         (symbols (mapcar (lambda (stub) (find-symbol (car stub) "NTOP.E2E")) stubs))
         (originals (mapcar #'symbol-function symbols)))
    (unwind-protect
         (progn
           (loop for symbol in symbols
                 for stub in stubs
                 do (setf (symbol-function symbol) (cdr stub)))
           (let ((route
                  (find "key-36" (ntop.e2e::route-catalog)
                        :key (function ntop.e2e::route-id)
                        :test (function string=))))
             (getf (ntop.e2e::%route-run-sleep-child-side
                    "btm" route (nth 3 (ntop.e2e::%route-subcases-expanded route))
                    "leftover" 12 80 250 1 nil nil)
                   :passed)))
      (loop for symbol in symbols
            for original in originals
            do (setf (symbol-function symbol) original)))))

(cl-weave:describe
 "screen left after Escape"
 (cl-weave:it
  "fails the owned kill dialog subcase unless the dashboard returns alone"
  (cl-weave:expect
   (mapcar #'%route-close-dialog-side-passed
           (list (%route-leftover-test-grid)
                 (%route-context-test-grid)
                 (%route-leftover-test-grid "Help    Esc to close")
                 (%route-leftover-test-grid "Sort By")))
   :to-equal (list t nil nil nil)))
 (cl-weave:it
  "fails the expanded widget subcase while a dialog or sort list remains"
  (let* ((route
          (find "key-36" (ntop.e2e::route-catalog)
                :key (function ntop.e2e::route-id)
                :test (function string=)))
         (subcase (nth 4 (ntop.e2e::%route-subcases-expanded route)))
         (before (%route-context-test-grid "Processes  Esc to go back")))
    (flet ((side (grid)
             (list :grid grid :initial-grid before
                   :projection (ntop.e2e:project-criterion-grid grid)
                   :initial-projection (ntop.e2e:project-criterion-grid before))))
      (flet ((passed (reference candidate)
               (values (ntop.e2e::%route-all-expected-actual
                        route "ntop" subcase (side reference) (side candidate)))))
        (let ((clean (%route-leftover-test-grid))
              (dialog (%route-leftover-test-grid "Select Signal"))
              (sort (%route-leftover-test-grid "Sort By")))
          (cl-weave:expect
           (list (passed clean clean)
                 (passed clean dialog)
                 (passed clean sort)
                 (passed dialog dialog))
           :to-equal (list t nil nil nil))))))))
