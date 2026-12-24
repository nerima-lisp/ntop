(in-package #:ntop.test)

#+darwin
(defstruct (%process-table-fake (:constructor %make-process-table-fake ()))
  "PROCESSES holds one (:pid :ruid :start :kernel-name :path-name) plist per process."
  (processes nil)
  (listing-failure nil)
  (unreadable-pids nil)
  (reads nil))

#+darwin
(defun %fake-process (pid path-name &key (ruid (sb-posix:getuid))
                                      (start 1700000000.000001d0)
                                      (kernel-name path-name))
  (list :pid pid :ruid ruid :start start
        :kernel-name kernel-name :path-name path-name))

#+darwin
(defun %call-with-process-table-fake (fake function)
  (flet ((find-process (pid)
           (find pid (%process-table-fake-processes fake)
                 :key (lambda (process) (getf process :pid)))))
    (cl-weave:with-mocked-functions
        (((symbol-function 'ntop.platform.darwin::%darwin-list-pids)
          (lambda ()
            (if (%process-table-fake-listing-failure fake)
                (values nil :read-failed)
                (values (mapcar (lambda (process) (getf process :pid))
                                (%process-table-fake-processes fake))
                        nil))))
         ((symbol-function 'ntop.platform.darwin::%darwin-metadata)
          (lambda (pid)
            (let ((process (find-process pid)))
              (list :pid pid
                    :ruid (getf process :ruid)
                    :name (getf process :kernel-name)
                    :start-time-unix-seconds (getf process :start)))))
         ((symbol-function 'ntop.platform.darwin::%darwin-info-decoded)
          (lambda (&rest arguments) (declare (ignore arguments)) nil))
         ((symbol-function 'ntop.platform.darwin::%darwin-rusage)
          (lambda (pid) (declare (ignore pid)) nil))
         ((symbol-function 'ntop.platform.darwin::%darwin-procargs2-identity)
          (lambda (pid)
            (push pid (%process-table-fake-reads fake))
            (unless (member pid (%process-table-fake-unreadable-pids fake))
              (let ((process (find-process pid)))
                (values (getf process :path-name)
                        (format nil "/bin/~A -x" (getf process :path-name)))))))
         ((symbol-function 'ntop.platform.darwin::%darwin-pidpath-name)
          (lambda (pid) (declare (ignore pid)) nil)))
      (funcall function))))

#+darwin
(defun %read-fake-process-names (fake cache)
  "Return the names of one collection and the PIDs whose KERN_PROCARGS2 it read."
  (setf (%process-table-fake-reads fake) nil)
  (let ((names nil))
    (%call-with-process-table-fake
     fake
     (lambda ()
       (ntop.platform.darwin:read-darwin-process-rows
        (lambda (rows)
          (setf names (mapcar (lambda (row) (getf row :name)) rows)))
        (lambda (reason) (setf names reason))
        :name-cache cache)))
    (list names (reverse (%process-table-fake-reads fake)))))

#+darwin
(defun %cached-process-pids (cache)
  (sort (loop for pid being the hash-keys
                of (ntop.platform.darwin::process-name-cache-records cache)
              collect pid)
        #'<))

#+darwin
(cl-weave:describe "Darwin process name cache"
  (cl-weave:it "reads no name again while every process is unchanged"
    (let ((fake (%make-process-table-fake))
          (cache (ntop.platform.darwin::make-process-name-cache)))
      (setf (%process-table-fake-processes fake)
            (list (%fake-process 11 "shell") (%fake-process 12 "editor" :ruid 1)))
      (cl-weave:expect (%read-fake-process-names fake cache)
                       :to-equal '(("shell" "editor") (11 12)))
      (cl-weave:expect (%read-fake-process-names fake cache)
                       :to-equal '(("shell" "editor") nil))))

  (cl-weave:it "reads the new name when a PID is reused one microsecond apart"
    (let ((fake (%make-process-table-fake))
          (cache (ntop.platform.darwin::make-process-name-cache)))
      (setf (%process-table-fake-processes fake)
            (list (%fake-process 11 "first" :kernel-name "worker"
                                            :start 1700000000.000001d0)))
      (%read-fake-process-names fake cache)
      (setf (%process-table-fake-processes fake)
            (list (%fake-process 11 "second" :kernel-name "worker"
                                             :start 1700000000.000002d0)))
      (cl-weave:expect (%read-fake-process-names fake cache)
                       :to-equal '(("second") (11)))))

  (cl-weave:it "reads the new name when exec changes the kernel name"
    (let ((fake (%make-process-table-fake))
          (cache (ntop.platform.darwin::make-process-name-cache)))
      (setf (%process-table-fake-processes fake) (list (%fake-process 11 "shell")))
      (%read-fake-process-names fake cache)
      (setf (%process-table-fake-processes fake) (list (%fake-process 11 "editor")))
      (cl-weave:expect (%read-fake-process-names fake cache)
                       :to-equal '(("editor") (11)))))

  (cl-weave:it "drops the records of processes missing from the last collection"
    (let* ((fake (%make-process-table-fake))
           (cache (ntop.platform.darwin::make-process-name-cache))
           (shell (%fake-process 11 "shell"))
           (editor (%fake-process 12 "editor")))
      (setf (%process-table-fake-processes fake) (list shell editor))
      (%read-fake-process-names fake cache)
      (cl-weave:expect (%cached-process-pids cache) :to-equal '(11 12))
      (setf (%process-table-fake-processes fake) (list editor))
      (%read-fake-process-names fake cache)
      (cl-weave:expect (%cached-process-pids cache) :to-equal '(12))))

  (cl-weave:it "retries an own process whose arguments could not be read"
    (let ((fake (%make-process-table-fake))
          (cache (ntop.platform.darwin::make-process-name-cache)))
      (setf (%process-table-fake-processes fake)
            (list (%fake-process 11 "long-worker" :kernel-name "long-w"))
            (%process-table-fake-unreadable-pids fake) '(11))
      (cl-weave:expect (%read-fake-process-names fake cache)
                       :to-equal '(("long-w") (11)))
      (cl-weave:expect (%cached-process-pids cache) :to-be-null)
      (setf (%process-table-fake-unreadable-pids fake) nil)
      (cl-weave:expect (%read-fake-process-names fake cache)
                       :to-equal '(("long-worker") (11)))
      (cl-weave:expect (%read-fake-process-names fake cache)
                       :to-equal '(("long-worker") nil))))

  (cl-weave:it "keeps the substitute name of another user's process"
    (let ((fake (%make-process-table-fake))
          (cache (ntop.platform.darwin::make-process-name-cache)))
      (setf (%process-table-fake-processes fake)
            (list (%fake-process 11 "daemon" :ruid (1+ (sb-posix:getuid))))
            (%process-table-fake-unreadable-pids fake) '(11))
      (%read-fake-process-names fake cache)
      (cl-weave:expect (%read-fake-process-names fake cache)
                       :to-equal '(("daemon") nil))))

  (cl-weave:it "keeps its records across a failed process listing"
    (let ((fake (%make-process-table-fake))
          (cache (ntop.platform.darwin::make-process-name-cache)))
      (setf (%process-table-fake-processes fake) (list (%fake-process 11 "shell")))
      (%read-fake-process-names fake cache)
      (setf (%process-table-fake-listing-failure fake) t)
      (cl-weave:expect (%read-fake-process-names fake cache)
                       :to-equal '(:read-failed nil))
      (setf (%process-table-fake-listing-failure fake) nil)
      (cl-weave:expect (%read-fake-process-names fake cache)
                       :to-equal '(("shell") nil))))

  #+darwin
  (cl-weave:it "gives a command only to own processes and keeps it cached"
    (let ((fake (%make-process-table-fake))
          (cache (ntop.platform.darwin::make-process-name-cache))
          (commands nil))
      (setf (%process-table-fake-processes fake)
            (list (%fake-process 11 "shell")
                  (%fake-process 12 "daemon" :ruid (1+ (sb-posix:getuid)))))
      (%call-with-process-table-fake
       fake
       (lambda ()
         (dotimes (sample 2)
           (ntop.platform.darwin:read-darwin-process-rows
            (lambda (rows)
              (push (mapcar (lambda (row) (getf row :command)) rows) commands))
            (lambda (reason) (error "The sample failed: ~S" reason))
            :name-cache cache))))
      (cl-weave:expect commands
                       :to-equal '(("/bin/shell -x" nil) ("/bin/shell -x" nil)))
      (cl-weave:expect (reverse (%process-table-fake-reads fake))
                       :to-equal '(11 12)))))
