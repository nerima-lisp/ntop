(in-package #:ntop.test)

(defun %tree-search-snapshot ()
  "launchd > root > parent > (victim > child > grandchild, sibling), and other."
  (ntop.app.domain:make-collection-snapshot
   :sampled-at 3d0
   :process-sample
   (ntop.process.domain:make-process-sample
    :sampled-at 3d0
    :signals nil
    :processes
    (loop for (pid ppid name) in '((1 0 "launchd") (2 1 "root") (3 2 "parent")
                                   (4 3 "victim") (5 4 "child")
                                   (6 5 "grandchild") (7 3 "sibling")
                                   (8 1 "other"))
          collect (ntop.process.domain:make-process-record
                   :pid pid :ppid ppid :name name :command name
                   :resident-memory-bytes 1048576)))))

(defun %tree-search-session ()
  (let ((session (%open-table-session
                  :process
                  :config (ntop.shared.application:make-application-config
                           :theme :default :process-default-tree-p t)
                  :count 1)))
    (funcall (ntop.app.application:application-composition-on-snapshot
              (%table-session-composition session))
             (%tree-search-snapshot))
    (dolist (value '(:process "victim"))
      (funcall (ntop.app.application:application-composition-on-action
                (%table-session-composition session))
               (%table-session-state session)
               (ntop.app.domain:make-app-action :kind :search :value value)))
    (%render-table-session session)))

(defun %tree-search-entries (session)
  (let* ((state (%table-session-state session))
         (config (%table-session-config session)))
    (mapcar
     (lambda (entry)
       (list (ntop.process.domain:process-row-pid
              (ntop.process.domain:process-tree-entry-row entry))
             (ntop.process.domain::process-tree-entry-last-child-p entry)
             (ntop.process.domain:process-tree-entry-matched-p entry)))
     (ntop.app.presentation::%screen-process-rows
      (%tree-search-snapshot) state config
      (ntop.app.presentation:screen-process-sort-state config state)
      (list :previous-sample nil)))))

(cl-weave:describe
 "process tree search"
 (cl-weave:it
  "keeps the ancestors and descendants of a match and drops the other branches"
  (cl-weave:expect
   (%tree-search-entries (%tree-search-session))
   :to-equal '((1 t nil) (2 t nil) (3 t nil) (4 t t) (5 t nil) (6 t nil))))
 (cl-weave:it
  "dims the kept rows that do not match"
  (let ((session (%tree-search-session)))
    (flet ((style-of (text)
             (multiple-value-bind (x y)
                 (%table-session-find-text session :process text)
               (cl-tty-kit:cell-style
                (cl-tty-kit:screen-cell (%table-session-screen session) x y)))))
      (cl-weave:expect
       (style-of "launchd")
       :to-equal (ntop.ui:presentation-theme-style :default :disabled-text))
      (cl-weave:expect
       (style-of "victim")
       :to-equal (ntop.ui:presentation-theme-style :default :text)))))
 (cl-weave:it
  "sums only the kept rows into a collapsed branch"
  (let* ((rows (loop for (pid ppid name) in '((3 0 "parent") (4 3 "victim")
                                              (7 3 "sibling"))
                     collect (ntop.process.domain:make-process-row
                              :pid pid :ppid ppid :name name :count 1)))
         (roots (ntop.process.domain:filter-process-tree
                 (ntop.process.domain:build-process-tree rows)
                 (lambda (row)
                   (string= (ntop.process.domain:process-row-name row) "victim"))))
         (entry (first (ntop.process.domain:process-tree-visible-rows
                        roots
                        (ntop.process.domain::process-tree-state-set-collapsed
                         (ntop.process.domain:make-process-tree-state) 3 t)))))
    (cl-weave:expect
     (ntop.process.domain:process-row-count
      (ntop.process.domain:process-tree-entry-row entry))
     :to-equal 2))))

(defun %gpu-search-rows (query &rest display-args)
  "Arrange three processes without GPU data as the process table does for QUERY."
  (let* ((rows (loop for (pid ppid name) in '((1 0 "parent") (2 1 "worker")
                                              (3 1 "worker"))
                     collect (ntop.process.domain:make-process-row
                              :pid pid :ppid ppid :name name :command name :count 1)))
         (predicate (second (process-query-test-result query))))
    (mapcar
     (lambda (entry)
       (if (ntop.process.domain:process-tree-entry-p entry)
           (ntop.process.domain:process-tree-entry-row entry)
           entry))
     (ntop.app.presentation::%screen-arrange-process-rows
      rows (remove-if-not predicate rows) predicate
      (apply #'ntop.process.domain:make-process-display display-args)
      (wp4-sort-state :key :pid)))))

(cl-weave:describe
 "process search without GPU data"
 (cl-weave:it-each
  (("gpu% < 4.2" () 3) ("gmem < 100 kb" () 3) ("gmem% < 4.2" () 3)
   ("gpu% < 4.2" (:grouped-p t) 2) ("gmem < 100 kb" (:grouped-p t) 2)
   ("gmem% < 4.2" (:grouped-p t) 2) ("!(gpu% > 0)" (:grouped-p t) 2)
   ("gpu% < 4.2" (:tree-p t) 3) ("gpu% > 0" () 0)
   ("gpu% > 0" (:grouped-p t) 0) ("gpu% > 0" (:tree-p t) 0))
  "query ~S with display ~S keeps ~D rows and leaves their GPU values missing"
  (query display-args expected-count)
  (let ((rows (apply #'%gpu-search-rows query display-args)))
    (cl-weave:expect (length rows) :to-equal expected-count)
    (cl-weave:expect
     (every (lambda (row)
              (not (or (ntop.process.domain:process-row-gpu-usage-percent row)
                       (ntop.process.domain:process-row-gpu-memory-bytes row)
                       (ntop.process.domain:process-row-gpu-memory-percent row))))
            rows)
     :to-be t))))

(defun %row-reuse-session (&rest config-args)
  (%open-table-session
   :process
   :config (apply #'ntop.shared.application:make-application-config
                  :theme :default config-args)))

(defun %row-reuse-builds (function)
  "Return how many times FUNCTION built the rows of every process."
  (let ((builds 0)
        (build #'ntop.app.presentation::%screen-ungrouped-process-rows))
    (cl-weave:with-mocked-functions
     (((symbol-function 'ntop.app.presentation::%screen-ungrouped-process-rows)
       (lambda (&rest arguments)
         (incf builds)
         (apply build arguments))))
     (funcall function))
    builds))

(cl-weave:describe
 "process row movement"
 (cl-weave:it
  "builds the rows once for a key press"
  (dolist (config-args '(() (:process-default-tree-p t)
                         (:process-default-grouped-p t)
                         (:process-sort-column :runtime-seconds
                          :process-columns (:pid-or-count :name-or-command :time))))
    (let ((session (apply #'%row-reuse-session config-args)))
      (cl-weave:expect
       (%row-reuse-builds (lambda () (%table-session-press session #\j #\j)))
       :to-equal 2)
      (cl-weave:expect (%table-session-index session :process) :to-equal 2))))
 (cl-weave:it
  "reuses the drawn rows in a view expanded while running"
  (let ((session (%row-reuse-session)))
    (%table-session-press session #\e)
    (cl-weave:expect
     (ntop.app.domain:app-state-expanded-p (%table-session-state session))
     :to-be t)
    (cl-weave:expect
     (%row-reuse-builds (lambda () (%table-session-press session #\j #\j)))
     :to-equal 2)))
 (cl-weave:it
  "builds the rows again for a sample it has not drawn"
  (let ((session (%row-reuse-session)))
    (cl-weave:expect
     (%row-reuse-builds
      (lambda ()
        (funcall (ntop.app.application:application-composition-on-snapshot
                  (%table-session-composition session))
                 (%table-test-snapshot 3))
        (%table-session-press session #\G)))
     :to-equal 2)
    (cl-weave:expect (%table-session-index session :process) :to-equal 2)))
 (cl-weave:it
  "walks a changed display before it is drawn"
  (let ((session (%row-reuse-session)))
    (setf (gethash :process-display (%table-session-states session))
          (ntop.process.domain:make-process-display :tree-p t))
    (let* ((state (%table-session-state session))
           (config (%table-session-config session))
           (snapshot (ntop.app.application::%composition-current-snapshot
                      (%table-session-composition session)))
           (sort-state (ntop.app.presentation:screen-process-sort-state
                        config state))
           (moved (ntop.app.presentation:screen-process-rows-to-move-in
                   snapshot state config sort-state (list :previous-sample nil))))
      (cl-weave:expect
       (every #'ntop.process.domain:process-tree-entry-p moved)
       :to-be t)))))

(defun %row-walk-undrawn (session &rest keys)
  "Press KEYS with no draw between them, as the loop handles queued input."
  (let ((state (%table-session-state session))
        (keymap (ntop.app.application:make-application-keymap-state)))
    (dolist (key keys session)
      (ntop.app.application:dispatch-application-input
       keymap
       (ntop.ui:make-input-meaning :kind :key :key key)
       (ntop.app.application::%input-context-for-state
        state (%table-session-config session))
       (lambda (action)
         (funcall (ntop.app.application:application-composition-on-action
                   (%table-session-composition session))
                  state action))
       (constantly nil)
       :now (incf (%table-session-clock session) 2d0)))))

(defun %row-walk-pids (session)
  "Return the pids of the rows a movement in SESSION would walk now."
  (let* ((state (%table-session-state session))
         (config (%table-session-config session)))
    (mapcar #'ntop.process.domain:process-row-pid
            (ntop.app.presentation:screen-process-rows-to-move-in
             (ntop.app.application::%composition-current-snapshot
              (%table-session-composition session))
             state config
             (ntop.app.presentation:screen-process-sort-state config state)
             (list :previous-sample
                   (ntop.app.application::%composition-previous-process-sample
                    (%table-session-composition session)))))))

(defun %row-walk-selected (session)
  (gethash :process-selected-key (%table-session-states session)))

(cl-weave:describe
 "process row movement after a change that is not drawn yet"
 (cl-weave:it
  "walks the new sort order"
  (let ((session (%open-table-session :process :count 3)))
    (%table-session-press session #\j #\k)
    (%row-walk-undrawn session #\I #\k)
    (cl-weave:expect (%row-walk-selected session) :to-equal '(:pid 101))))
 (cl-weave:it
  "walks the rows a new search keeps"
  (let ((session (%open-table-session :process :count 3)))
    (dolist (value '(:process "proc01"))
      (funcall (ntop.app.application:application-composition-on-action
                (%table-session-composition session))
               (%table-session-state session)
               (ntop.app.domain:make-app-action :kind :search :value value)))
    (cl-weave:expect (%row-walk-pids session) :to-equal '(101))))
 (cl-weave:it
  "builds the rows again when the CPU normalization differs"
  (let* ((session (%row-reuse-session))
         (state (%table-session-state session))
         (snapshot (ntop.app.application::%composition-current-snapshot
                    (%table-session-composition session))))
    (flet ((builds (&rest config-args)
             (let* ((config (apply #'ntop.shared.application:make-application-config
                                   :theme :default config-args))
                    (sort-state (ntop.app.presentation:screen-process-sort-state
                                 config state)))
               (%row-reuse-builds
                (lambda ()
                  (ntop.app.presentation:screen-process-rows-to-move-in
                   snapshot state config sort-state (list :previous-sample nil)))))))
      (cl-weave:expect (builds) :to-equal 0)
      (cl-weave:expect (builds :unnormalized-cpu-p t) :to-equal 1)))))

(defun %row-clock-session (&rest config-args)
  "Show processes 1 to 4, started in an order that differs from their pid order."
  (let ((session (apply #'%row-reuse-session
                        (append config-args
                                '(:process-columns (:pid-or-count :name-or-command :time)
                                  :process-default-grouped-p nil)))))
    (funcall (ntop.app.application:application-composition-on-snapshot
              (%table-session-composition session))
             (ntop.app.domain:make-collection-snapshot
              :sampled-at 3d0
              :process-sample
              (ntop.process.domain:make-process-sample
               :sampled-at 3d0
               :signals nil
               :processes
               (loop for (pid start) in '((1 950) (2 700) (3 800) (4 960))
                     collect (ntop.process.domain:make-process-record
                              :pid pid :ppid 0 :name "p" :command "p"
                              :start-time-unix-seconds start)))))
    session))

(defun %row-clock-search-session (&rest config-args)
  "Draw, at time 1000, the processes younger than 100 seconds."
  (let ((session (apply #'%row-clock-session :process-sort-column :pid config-args)))
    (dolist (value '(:process "time < 100s"))
      (funcall (ntop.app.application:application-composition-on-action
                (%table-session-composition session))
               (%table-session-state session)
               (ntop.app.domain:make-app-action :kind :search :value value)))
    (%render-table-session session 1000)))

(cl-weave:describe
 "process row movement over ages"
 (cl-weave:it
  "walks the drawn order of a sort by age"
  (let ((session (%row-clock-session :process-sort-column :runtime-seconds)))
    (%render-table-session session 1000)
    (%row-walk-undrawn session #\k)
    (cl-weave:expect (%row-walk-selected session) :to-equal '(:pid 2))
    (%row-walk-undrawn session #\j #\j)
    (cl-weave:expect (%row-walk-selected session) :to-equal '(:pid 1))
    (%render-table-session session 2000)
    (%row-walk-undrawn session #\j)
    (cl-weave:expect (%row-walk-selected session) :to-equal '(:pid 4))))
 (cl-weave:it
  "keeps the drawn order when a kill target is resolved in between"
  (let ((session (%row-clock-session :process-sort-column :runtime-seconds)))
    (%render-table-session session 1000)
    (ntop.app.presentation:resolve-selected-process-targets
     (%table-session-state session) (%table-session-config session)
     (ntop.app.application::%composition-current-snapshot
      (%table-session-composition session))
     nil)
    (%row-walk-undrawn session #\j #\j)
    (cl-weave:expect (%row-walk-selected session) :to-equal '(:pid 1))))
 (cl-weave:it
  "walks the drawn rows of a search by age after they have aged out"
  (let ((session (%row-clock-search-session)))
    (cl-weave:expect (%row-walk-pids session) :to-equal '(4 1))))
 (cl-weave:it
  "reuses the drawn rows while a search is applied"
  (let ((session (%row-clock-search-session)))
    (cl-weave:expect
     (%row-reuse-builds (lambda () (%row-walk-pids session)))
     :to-equal 0))))

(defun %row-kill-pids (session)
  "Return the pids a kill in SESSION would signal now."
  (sort (copy-list
         (ntop.app.presentation:resolve-selected-process-targets
          (%table-session-state session) (%table-session-config session)
          (ntop.app.application::%composition-current-snapshot
           (%table-session-composition session))
          (ntop.app.application::%composition-previous-process-sample
           (%table-session-composition session))))
        #'<))

(cl-weave:describe
 "kill targets of a search by age"
 (cl-weave:it
  "signals the selected row on the screen"
  (let ((session (%row-clock-search-session)))
    (%table-session-press session "Enter")
    (%render-table-session session 1000)
    (%row-walk-undrawn session #\k)
    (cl-weave:expect (%row-walk-selected session) :to-equal '(:pid 4))
    (cl-weave:expect (%row-kill-pids session) :to-equal '(4))))
 (cl-weave:it
  "signals the drawn members of the selected group"
  (let ((session (%row-clock-search-session :process-default-grouped-p t)))
    (cl-weave:expect (%row-kill-pids session) :to-equal '(1 4)))))
