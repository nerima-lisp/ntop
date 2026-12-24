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
                           :theme :default :process-default-tree-p t
                           :process-default-grouped-p nil)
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
      (ntop.app.presentation::%screen-process-sort-state config state)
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
  (dolist (config-args '(() (:process-default-tree-p t
                             :process-default-grouped-p nil)
                         (:process-default-grouped-p t)))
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
  "builds the rows for each movement when their order depends on the clock"
  (let ((session (%row-reuse-session
                  :process-sort-column :runtime-seconds
                  :process-columns '(:pid-or-count :name-or-command
                                     :time))))
    (cl-weave:expect
     (%row-reuse-builds (lambda () (%table-session-press session #\j)))
     :to-equal 2)))
 (cl-weave:it
  "walks a changed display before it is drawn"
  (let ((session (%row-reuse-session)))
    (setf (gethash :process-display (%table-session-states session))
          (ntop.process.domain:make-process-display :tree-p t))
    (let* ((state (%table-session-state session))
           (config (%table-session-config session))
           (snapshot (ntop.app.application::%composition-current-snapshot
                      (%table-session-composition session)))
           (sort-state (ntop.app.presentation::%screen-process-sort-state
                        config state))
           (moved (ntop.app.presentation::%screen-process-rows-to-move-in
                   snapshot state config sort-state (list :previous-sample nil))))
      (cl-weave:expect
       (every #'ntop.process.domain:process-tree-entry-p moved)
       :to-be t)))))
