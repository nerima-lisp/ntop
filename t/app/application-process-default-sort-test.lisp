(in-package #:ntop.test)

(defun %default-sort-session (&rest arguments)
  (multiple-value-bind (config status)
      (ntop.cli::%config-from-invocation (cli-test-parse arguments))
    (unless (eql status 0)
      (error "Arguments ~S ended with status ~S." arguments status))
    (unless (intersection '("--group_processes" "--tree") arguments :test #'string=)
      (setf (ntop.shared.application:application-config-process-default-grouped-p
             config)
            nil))
    (%open-table-session :process :config config :columns 200)))

(cl-weave:describe "Process default sort"
  (cl-weave:it-each
      (("name" "Name(n)▲" "proc00") ("pid" "PID(p)▲" "proc00")
       ("cpu%" "CPU%(c)▼" "proc00") ("mem" "Mem%(m)▼" "proc39")
       ("command" "Name(n)▲" "proc00") ("count" "PID(p)▲" "proc00")
       ("virt" "CPU%(c)▼" "proc00") ("nice" "CPU%(c)▼" "proc00")
       ("gmem" "CPU%(c)▼" "proc00") ("gpu%" "CPU%(c)▼" "proc00")
       ("swap" "CPU%(c)▼" "proc00") ("SWAP" "CPU%(c)▼" "proc00"))
      "starts ~A as ~A"
      (column header first-row)
    (cl-weave:expect
     (%table-session-sorted-p
      (%default-sort-session "--process_default_sort" column)
      :process header first-row)
     :to-be t))
  (cl-weave:it-each
      (("--process_command" "name" "Command(n)▲")
       ("--group_processes" "pid" "Count▲")
       ("--tree" "virt" "PID(p)▲") ("--tree" "swap" "PID(p)▲"))
      "maps the default sort to the column shown with ~A"
      (flag column header)
    (cl-weave:expect
     (not (null (%table-session-find-text
                 (%default-sort-session flag "--process_default_sort" column)
                 :process header)))
     :to-be t))
  (cl-weave:it-each
      ((("--tree") "PID(p)▲")
       (("--tree" "--process_default_sort" "cpu%") "CPU%(c)▼")
       (() "CPU%(c)▼"))
      "starts ~S with ~A"
      (arguments header)
    (cl-weave:expect
     (not (null (%table-session-find-text
                 (apply #'%default-sort-session arguments) :process header)))
     :to-be t))
  (cl-weave:it "reverses the shown default column when it is selected again"
    (let ((session (%default-sort-session "--process_default_sort" "command")))
      (%table-session-press session "n")
      (cl-weave:expect
       (not (null (%table-session-find-text session :process "Name(n)▼")))
       :to-be t)))
  (cl-weave:it "opens the sort list on the shown default column"
    (let ((session (%default-sort-session "--process_default_sort" "virt")))
      (%table-session-press session "s")
      (cl-weave:expect
       (%panel-session-choice-highlighted-p session :cpu-percent) :to-be t)))
  (cl-weave:it "falls back to the first column when CPU% is not shown"
    (let ((config (ntop.shared.application:make-application-config
                   :process-sort-column :nice
                   :process-columns '(:name-or-command :memory))))
      (cl-weave:expect
       (%table-session-sorted-p (%open-table-session :process :config config)
                                :process "Name(n)▲" "proc00")
       :to-be t)))
  (cl-weave:it "keeps an explicit order for a column that is shown"
    (let ((config (ntop.shared.application:make-application-config
                   :process-sort-column :command
                   :process-sort-order :descending)))
      (cl-weave:expect
       (%table-session-sorted-p (%open-table-session :process :config config)
                                :process "Name(n)▼" "proc39")
       :to-be t))))
