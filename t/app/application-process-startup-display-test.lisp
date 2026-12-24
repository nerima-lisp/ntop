(in-package #:ntop.test)

(defun %startup-display-shown (config)
  "Return whether the first screen of CONFIG shows a tree and a count of grouped rows."
  (let ((session (%open-table-session :process :count 1 :config config)))
    (%display-session-collect session 4d0 (%display-family))
    (%display-shown session "├─" "Count")))

(cl-weave:describe "Process display at startup"
  (cl-weave:it-each
      ((() (nil t))
       (("--tree") (t nil))
       (("-T") (t nil))
       (("--tree" "--tree_collapse") (nil nil))
       (("--tree_collapse") (nil t))
       (("--group_processes") (nil t))
       (("-g" "--tree") (nil t))
       (("--tree" "-g") (nil t)))
      "shows for ~S a tree and groups: ~S"
      (arguments shown)
    (multiple-value-bind (config status)
        (ntop.cli::%config-from-invocation (cli-test-parse arguments))
      (cl-weave:expect status :to-equal 0)
      (cl-weave:expect (%startup-display-shown config) :to-equal shown)))
  (cl-weave:it-each
      ((() (nil t))
       ((:process-default-tree-p t) (t nil))
       ((:process-default-tree-p t :process-default-grouped-p t) (nil t))
       ((:process-default-tree-p nil :process-default-grouped-p nil) (nil nil)))
      "shows for the settings ~S a tree and groups: ~S"
      (settings shown)
    (cl-weave:expect
     (%startup-display-shown
      (apply #'ntop.shared.application:make-application-config settings))
     :to-equal shown)))
