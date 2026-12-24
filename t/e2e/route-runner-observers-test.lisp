(in-package #:ntop.e2e.test)

(defun route-tree-test-grid (selected-name &optional (expanded-p t))
  (let* ((grid (ntop.e2e:make-terminal-grid :rows 16 :cols 64))
         (top 7)
         (header 8)
         (parent-row 9)
         (child-row 10)
         (other-row (if expanded-p 11 child-row))
         (bottom 12)
         (parent-name "ntop-t-parent")
         (child-name "ntop-t-child"))
    (criterion-test-write grid top 0 "38;5;7;49" "┌")
    (criterion-test-write grid top 2 "38;5;8;49" "─ Processes ─")
    (criterion-test-write grid top 63 "38;5;7;49" "┐")
    (criterion-test-write grid header 0 "38;5;7;49" "│")
    (criterion-test-write grid header 2 "1;38;5;2;49" "Count Name(n) CPU%(c)")
    (criterion-test-write grid header 63 "38;5;7;49" "│")
    (dolist (row (if expanded-p
                     (list parent-row child-row other-row)
                   (list parent-row other-row)))
      (criterion-test-write grid row 63 "38;5;7;49" "│"))
    (criterion-test-write grid parent-row 0
                          (if (string= selected-name parent-name)
                              "38;5;1;48;5;12"
                            "39;49")
                          (format nil "│  0 ~a" parent-name))
    (when expanded-p
      (criterion-test-write grid child-row 0
                            (if (string= selected-name child-name)
                                "38;5;1;48;5;12"
                              "39;49")
                            (format nil "│  0 └─ 1 ~a" child-name)))
    (criterion-test-write grid other-row 0 "39;49" "│  0 ntop-t-sibling")
    (criterion-test-write grid bottom 0 "38;5;7;49" "└")
    (criterion-test-write grid bottom 63 "38;5;7;49" "┘")
    grid))

(cl-weave:describe "route observer dispatch"
                   (cl-weave:it
                    "dispatches CPU frequency observations against powermetrics"
                    (let* ((route
                            (find "cpu-frequency"
                                  (ntop.e2e::route-catalog)
                                  :key
                                  (function ntop.e2e::route-id)
                                  :test
                                  (function string=)))
                           (subcase
                            (first (ntop.e2e::%route-subcases-expanded route)))
                           (grid (criterion-test-grid 12 40 "")))
                      (criterion-test-write grid 1 2 "0" "CPU MHz")
                      (criterion-test-write grid 2 5 "0" "1000")
                      (multiple-value-bind (passed actual cause)
                          (ntop.e2e::%route-observer-state-p route
                                                             "btm-self"
                                                             subcase
                                                             (list :grid
                                                                   grid
                                                                   :powermetrics-before-values
                                                                   (list
                                                                    (cons
                                                                     "P cluster"
                                                                     1000))
                                                                   :powermetrics-after-values
                                                                   (list
                                                                    (cons
                                                                     "P cluster"
                                                                     1000)))
                                                             :reference)
                        (cl-weave:expect passed :to-be t)
                        (cl-weave:expect actual
                                         :to-equal
                                         (list :ui-mhz
                                               (list 1000)
                                               :cluster-averages
                                               (list
                                                (cons "P cluster" 1000.0d0))))
                        (cl-weave:expect cause :to-equal nil))))
                   (cl-weave:it
                    "reads MHz from the CPU list framed beside the graph"
                    (let ((grid (ntop.e2e:make-terminal-grid :rows 6 :cols 40)))
                      (loop for line in '("┌ CPU ─ 1.0 ─────┐┌────────────────────┐"
                                          "│100%│ 4000      ││CPU   Use   MHz     │"
                                          "│    │ 4000      ││CPU0  1%    1000    │"
                                          "│    │ 4000      ││CPU1  1%    2000    │"
                                          "│  0%│ 4000      ││                    │"
                                          "└────────────────┘└────────────────────┘")
                            for row from 0
                            do (criterion-test-write grid row 0 "0" line))
                      (cl-weave:expect
                       (ntop.e2e::%route-observer-cpu-mhz-values grid)
                       :to-equal '(1000 2000))))
                   (cl-weave:it
 "requires unique CPU cluster matches while allowing several cores per cluster"
 (let* ((side
         (list :powermetrics-before-values
               (list (cons "P cluster" 1000) (cons "E cluster" 2000))
               :powermetrics-after-values
               (list (cons "P cluster" 1000) (cons "E cluster" 2000))))
        (grid (criterion-test-grid 12 40 ""))
        (ambiguous-grid (criterion-test-grid 12 40 "")))
   (criterion-test-write grid 1 2 "0" "CPU MHz")
   (criterion-test-write grid 2 5 "0" "1000")
   (criterion-test-write grid 3 5 "0" "1000")
   (criterion-test-write grid 4 5 "0" "2000")
   (criterion-test-write grid 5 5 "0" "2000")
   (cl-weave:expect
    (nth-value 0 (ntop.e2e::%route-observer-cpu-frequency-p side grid))
    :to-be
    t)
   (criterion-test-write ambiguous-grid 1 2 "0" "CPU MHz")
   (criterion-test-write ambiguous-grid 2 5 "0" "1000")
   (criterion-test-write ambiguous-grid 3 5 "0" "1050")
   (cl-weave:expect
    (nth-value
     0
     (ntop.e2e::%route-observer-cpu-frequency-p
      (list :powermetrics-before-values
            (list (cons "P cluster" 1000) (cons "E cluster" 1050))
            :powermetrics-after-values
            (list (cons "P cluster" 1000) (cons "E cluster" 1050)))
      ambiguous-grid))
    :to-be
    nil)))
                   (cl-weave:it
                    "dispatches semantic tree observations from route metadata"
                    (let* ((route
                            (find "key-47"
                                  (ntop.e2e::route-catalog)
                                  :key
                                  (function ntop.e2e::route-id)
                                  :test
                                  (function string=)))
                           (subcase
                            (first (ntop.e2e::%route-subcases-expanded route)))
                           (grid (criterion-test-grid 12 40 "1234 sshd")))
                      (multiple-value-bind (passed actual cause)
                          (ntop.e2e::%route-observer-state-p route
                                                             "btm-self"
                                                             subcase
                                                             (list :initial-grid
                                                                   grid
                                                                   :grid
                                                                   grid)
                                                             :reference)
                        (cl-weave:expect (getf subcase :probe) :to-equal :tree)
                        (cl-weave:expect passed :to-be nil)
                        (cl-weave:expect actual
                                         :to-equal
                                         (ntop.e2e::%route-observer-process-rows
                                          grid))
                        (cl-weave:expect cause
                                         :to-equal
                                         "tree action did not produce its expected transition")))))
(cl-weave:describe
 "process-tree observers"
 (cl-weave:it
  "detects collapsing a selected process-tree parent"
  (let* ((route
          (find "key-20" (ntop.e2e::route-catalog)
                :key (function ntop.e2e::route-id)
                :test (function string=)))
         (subcase
          (find :tree (ntop.e2e::%route-subcases-expanded route)
                :key (lambda (case) (getf case :probe))
                :test (function eq)))
         (initial (route-tree-test-grid "ntop-t-parent"))
         (collapsed (route-tree-test-grid "ntop-t-parent" nil))
         (unchanged (route-tree-test-grid "ntop-t-parent")))
    (multiple-value-bind (passed actual cause)
        (ntop.e2e::%route-observer-state-p
         route "btm-self" subcase
         (list :initial-grid initial :grid collapsed) :reference)
      (cl-weave:expect passed :to-be t)
      (cl-weave:expect actual
                       :to-equal
                       (ntop.e2e::%route-observer-process-rows collapsed))
      (cl-weave:expect cause :to-equal nil))
    (cl-weave:expect
     (nth-value
      0
      (ntop.e2e::%route-observer-state-p
       route "btm-self" subcase
       (list :initial-grid initial :grid unchanged) :reference))
     :to-be nil)))
 (cl-weave:it
  "detects expanding a selected process-tree parent"
  (let* ((route
          (find "key-21" (ntop.e2e::route-catalog)
                :key (function ntop.e2e::route-id)
                :test (function string=)))
         (subcase
          (find :tree (ntop.e2e::%route-subcases-expanded route)
                :key (lambda (case) (getf case :probe))
                :test (function eq)))
         (initial (route-tree-test-grid "ntop-t-parent" nil))
         (expanded (route-tree-test-grid "ntop-t-parent"))
         (unchanged (route-tree-test-grid "ntop-t-parent" nil)))
    (multiple-value-bind (passed actual cause)
        (ntop.e2e::%route-observer-state-p
         route "btm-self" subcase
         (list :initial-grid initial :grid expanded) :reference)
      (cl-weave:expect passed :to-be t)
      (cl-weave:expect actual
                       :to-equal
                       (ntop.e2e::%route-observer-process-rows expanded))
      (cl-weave:expect cause :to-equal nil))
    (cl-weave:expect
     (nth-value
      0
      (ntop.e2e::%route-observer-state-p
       route "btm-self" subcase
       (list :initial-grid initial :grid unchanged) :reference))
     :to-be nil)))
 (cl-weave:it
  "identifies either selected process row when two rows are present"
  (labels ((grid-with-selection (selected-index)
             (let* ((grid (ntop.e2e:make-terminal-grid :rows 16 :cols 64))
                    (blank-row 9)
                    (parent-row 10)
                    (child-row 11)
                    (bottom 12))
               (criterion-test-write grid 7 0 "38;5;7;49" "┌")
               (criterion-test-write grid 7 2 "38;5;8;49" "─ Processes ─")
               (criterion-test-write grid 7 63 "38;5;7;49" "┐")
               (criterion-test-write grid 8 0 "38;5;7;49" "│")
               (criterion-test-write grid 8 2 "1;38;5;2;49"
                                     "Count Name(n) CPU%(c)")
               (criterion-test-write grid 8 63 "38;5;7;49" "│")
               (dolist (row (list blank-row parent-row child-row))
                 (criterion-test-write grid row 0 "38;5;7;49" "│")
                 (criterion-test-write grid row 63 "38;5;7;49" "│"))
               (loop for row in (list parent-row child-row)
                     for index from 0
                     for style = (if (= index selected-index)
                                     "38;5;0;48;5;12"
                                   "39;49")
                     for name in (list "ntop-t-parent" "└─ 1 ntop-t-child")
                     do (criterion-test-write
                         grid row 1 style (format nil "  0 ~a" name)))
               (criterion-test-write grid bottom 0 "38;5;7;49" "└")
               (criterion-test-write grid bottom 63 "38;5;7;49" "┘")
               grid)))
    (dolist (expected-index (list 0 1))
      (let ((grid (grid-with-selection expected-index)))
        (cl-weave:expect
         (length (ntop.e2e::%route-observer-process-rows grid))
         :to-equal 2)
        (cl-weave:expect
         (multiple-value-list
          (ntop.e2e::%route-observer-process-selection-index grid))
         :to-equal
         (list expected-index 1)))))))
(cl-weave:describe
 "mouse observer transitions"
 (cl-weave:it
  "requires the expected frame or clicked table header to change"
  (labels ((find-route (id)
             (find id
                   (ntop.e2e::route-catalog)
                   :key (function ntop.e2e::route-id)
                   :test (function string=)))
           (observe (route subcase before after)
             (nth-value
              0
              (ntop.e2e::%route-observer-state-p
               route
               "btm-self"
               subcase
               (list :initial-grid before :grid after)
               :reference)))
           (frame-grid (selected-index)
             (let ((grid (ntop.e2e:make-terminal-grid :rows 12 :cols 40))
                   (frames (list (list 0 3 0 11)
                                 (list 0 3 14 25)
                                 (list 4 7 0 11)
                                 (list 4 7 14 25)
                                 (list 8 11 0 11)
                                 (list 8 11 14 25))))
               (loop for frame in frames
                     for index from 0
                     do
                        (destructuring-bind (top bottom left right) frame
                          (let ((style
                                  (if (eql index selected-index)
                                      "38;5;12;49"
                                      "39;49")))
                            (criterion-test-write grid top left style "┌")
                            (criterion-test-write grid top right style "┐")
                            (criterion-test-write grid bottom left style "└")
                            (criterion-test-write grid bottom right style "┘")
                            (when (= index 1)
                              (criterion-test-write
                               grid top (+ left 2) "0" "Memory")))))
               grid))
           (table-grid (title header)
             (let ((grid (criterion-test-grid 12 40 "")))
               (criterion-test-write
                grid 8 2 "0" (concatenate (quote string) title "            "))
               (criterion-test-write
                grid 9 2 "0" (concatenate (quote string) header
                                          "                        "))
               grid)))
    (loop for id in (list "mouse-75" "mouse-76")
          for route = (find-route id)
          for subcase = (first (ntop.e2e::%route-subcases-expanded route))
          for before = (frame-grid 0)
          for selected = (frame-grid 1)
          for wrong = (frame-grid 2)
          for unrelated = (frame-grid 0)
          do
             (criterion-test-write unrelated 10 30 "0" "changed")
             (cl-weave:expect (getf subcase :probe) :to-equal :mouse)
             (cl-weave:expect (observe route subcase before selected) :to-be t)
             (cl-weave:expect (observe route subcase before wrong) :to-be nil)
             (cl-weave:expect
              (ntop.e2e::%route-observer-grid-changed-p before unrelated)
              :to-be
              t)
             (cl-weave:expect
              (observe route subcase before unrelated)
              :to-be
              nil))
    (loop for context in (list "temperature table" "disk table")
          for route = (find-route "mouse-80")
          for subcase = (find context
                              (ntop.e2e::%route-subcases-expanded route)
                              :key (function (lambda (case) (getf case :context)))
                              :test (function string=))
          for title = (if (string= context "temperature table")
                          "Temperatures"
                          "Disks")
          for target = (if (string= context "temperature table")
                           "Sensor(s)"
                           "Disk(d)")
          for before = (table-grid
                        title (concatenate (quote string) target "▼"))
          for selected = (table-grid
                          title (concatenate (quote string) target "▲"))
          for unrelated = (table-grid
                           title (concatenate (quote string) target "▼"))
          do
             (criterion-test-write unrelated 10 30 "0" "changed")
             (cl-weave:expect (getf subcase :probe) :to-equal :mouse)
             (cl-weave:expect (observe route subcase before selected) :to-be t)
             (cl-weave:expect
              (ntop.e2e::%route-observer-grid-changed-p before unrelated)
              :to-be
              t)
             (cl-weave:expect
              (observe route subcase before unrelated)
              :to-be
              nil)))))

(cl-weave:describe
 "help content section observation"
 (cl-weave:it
  "does not interpret the chooser list as the active help section"
  (let ((grid (ntop.e2e:make-terminal-grid :rows 4 :cols 80)))
    (criterion-test-write grid 1 0 "0" "│Scroll to browse or press the number key")
    (criterion-test-write grid 2 0 "0" "│1 - General")
    (criterion-test-write grid 3 0 "0" "│2 - CPU widget")
    (cl-weave:expect
     (ntop.e2e::%route-observer-help-content-section-number grid 2)
     :to-equal
     nil)))
 (cl-weave:it
  "completes only after the chooser transitions to the requested section"
  (let ((chooser (ntop.e2e:make-terminal-grid :rows 4 :cols 80))
        (content (ntop.e2e:make-terminal-grid :rows 4 :cols 80))
        (subcase (list :input "2" :fixture-setup-help-state :chooser)))
    (criterion-test-write chooser 1 0 "0"
                          "│Scroll to browse or press the number key")
    (criterion-test-write chooser 2 0 "0" "│1 - General")
    (criterion-test-write chooser 3 0 "0" "│2 - CPU widget")
    (criterion-test-write content 1 0 "0" "│2 - CPU widget")
    (cl-weave:expect
     (ntop.e2e::%route-observer-completion-p
      :help-content-section subcase chooser content)
     :to-be
     t)
    (cl-weave:expect
     (ntop.e2e::%route-observer-completion-p
      :help-content-section subcase chooser chooser)
     :to-be
     nil)))
 (cl-weave:it
  "recognizes the numeric setup section before selecting another section"
  (let ((initial (ntop.e2e:make-terminal-grid :rows 4 :cols 80))
        (content (ntop.e2e:make-terminal-grid :rows 4 :cols 80))
        (subcase (list :input "1" :fixture-setup-help-state 2)))
    (criterion-test-write initial 1 0 "0" "│2 - CPU widget")
    (criterion-test-write content 1 0 "0" "│1 - General")
    (cl-weave:expect
     (ntop.e2e::%route-observer-help-content-section-number initial 2)
     :to-equal
     2)
    (cl-weave:expect
     (ntop.e2e::%route-observer-completion-p
      :help-content-section subcase initial content)
     :to-be
     t)))
 (cl-weave:it
  "matches the requested section when section 6 appears first after movement"
  (let ((chooser (ntop.e2e:make-terminal-grid :rows 4 :cols 80)))
    (criterion-test-write chooser 1 0 "0"
                          "│Scroll to browse or press the number key")
    (criterion-test-write chooser 2 0 "0" "│1 - General")
    (criterion-test-write chooser 3 0 "0" "│2 - CPU widget")
    (dolist (target '(7 8 9))
      (let ((content (ntop.e2e:make-terminal-grid :rows 4 :cols 80))
            (subcase
              (list :input (princ-to-string target)
                    :fixture-setup-help-state :chooser)))
        (criterion-test-write content 1 0 "0" "│6 - Temperature widget")
        (criterion-test-write
         content 2 0 "0" (format nil "│~d - Requested section" target))
        (cl-weave:expect
         (ntop.e2e::%route-observer-completion-p
          :help-content-section subcase chooser content)
         :to-be
         t))))))
(cl-weave:describe
 "graph wheel observer dispatch"
 (cl-weave:it
  "accepts wheel gestures as graph window transitions"
  (let* ((route
          (find "mouse-73"
                (ntop.e2e::route-catalog)
                :key (function ntop.e2e::route-id)
                :test (function string=)))
         (subcase (first (ntop.e2e::%route-subcases-expanded route)))
         (before (criterion-test-grid 12 40 ""))
         (after (criterion-test-grid 12 40 "")))
    (criterion-test-write before 0 0 "0" "CPU 60s 0s 60s")
    (criterion-test-write after 0 0 "0" "CPU 45s 0s 60s")
    (multiple-value-bind (passed actual cause)
        (ntop.e2e::%route-observer-state-p
         route "btm-self" subcase
         (list :initial-grid before :grid after)
         :reference)
      (cl-weave:expect (getf subcase :probe) :to-equal :graph)
      (cl-weave:expect (ntop.e2e::route-action route)
                       :to-equal "Scroll up")
      (cl-weave:expect passed :to-be t)
      (cl-weave:expect actual :to-equal "Scroll up")
      (cl-weave:expect cause :to-equal nil))))
 (cl-weave:it
 "accepts a wheel-down transition as graph zoom out"
 (let* ((route
         (find "mouse-74"
               (ntop.e2e::route-catalog)
               :key (function ntop.e2e::route-id)
               :test (function string=)))
        (subcase (first (ntop.e2e::%route-subcases-expanded route)))
        (before (criterion-test-grid 12 40 ""))
        (after (criterion-test-grid 12 40 "")))
   (criterion-test-write before 0 0 "0" "CPU 45s 0s 60s")
   (criterion-test-write after 0 0 "0" "CPU 60s 0s 60s")
   (multiple-value-bind (passed actual cause)
       (ntop.e2e::%route-observer-state-p
        route "btm-self" subcase
        (list :initial-grid before :grid after)
        :reference)
     (cl-weave:expect (getf subcase :probe) :to-equal :graph)
     (cl-weave:expect (ntop.e2e::route-action route)
                      :to-equal "Scroll down")
     (cl-weave:expect passed :to-be t)
     (cl-weave:expect actual :to-equal "Scroll down")
     (cl-weave:expect cause :to-equal nil)))))
(cl-weave:describe "basic memory route"
 (cl-weave:it "opens basic mode on the memory section for its percentage key"
  (let* ((route
           (find "Toggle memory values" (ntop.e2e::route-catalog)
                 :key #'ntop.e2e::route-action :test #'equal))
         (subcase
           (find "basic memory" (ntop.e2e::%route-subcases-expanded route)
                 :key (lambda (entry) (getf entry :context)) :test #'equal)))
    (cl-weave:expect
     (ntop.e2e::%route-base-arguments
      "ntop" #p"/tmp/route.toml" route subcase "/tmp")
     :to-equal '("--basic" "--default-widget-type" "mem"
                 "--default-widget-count" "1"))
    (flet ((state-p (before after)
             (let ((initial (criterion-test-grid 12 40 ""))
                   (grid (criterion-test-grid 12 40 "")))
               (criterion-test-write initial 3 1 "0" before)
               (criterion-test-write grid 3 1 "0" after)
               (and (ntop.e2e::%route-action-state-p
                     route "paired" subcase
                     (list :initial-grid initial :grid grid) :candidate)
                    t))))
      (cl-weave:expect (state-p "RAM[|| 2.0GiB/8.0GiB]" "RAM[||  25%]") :to-be t)
      (cl-weave:expect (state-p "RAM[|| 2.0GiB/8.0GiB]" "RAM[|| 2.0GiB/8.0GiB]")
                       :to-be nil)))))
