(in-package #:ntop.test)

(defun %display-process (pid ppid name &rest slots)
  (apply #'ntop.process.domain:make-process-record
         :pid pid :ppid ppid :name name
         (append slots (list :ps-fallback-cpu-percent 1d0
                             :command (format nil "/bin/~A --flag" name)
                             :resident-memory-bytes 1048576))))

(defun %display-family ()
  "Return a parent with two children beside two processes that share a name."
  (list (%display-process 10 1 "parent" :ps-fallback-cpu-percent 50d0)
        (%display-process 11 10 "childa" :ps-fallback-cpu-percent 40d0)
        (%display-process 12 10 "childb" :ps-fallback-cpu-percent 30d0)
        (%display-process 20 1 "twin" :ps-fallback-cpu-percent 20d0)
        (%display-process 21 1 "twin" :ps-fallback-cpu-percent 10d0)))

(defun %display-session-collect (session sampled-at processes)
  (funcall (ntop.app.application:application-composition-on-snapshot
            (%table-session-composition session))
           (ntop.app.domain:make-collection-snapshot
            :sampled-at sampled-at
            :memory-sample
            (ntop.memory.domain:make-memory-sample
             :sampled-at sampled-at
             :ram-used-bytes 1073741824 :ram-total-bytes 8589934592)
            :process-sample
            (ntop.process.domain:make-process-sample
             :sampled-at sampled-at :processes processes)))
  (%render-table-session session))

(defun %open-display-session (keys)
  (let ((session
          (%open-table-session
           :process
           :count 1
           :config (ntop.shared.application:make-application-config
                    :theme :default :process-default-grouped-p nil))))
    (%display-session-collect session 4d0 (%display-family))
    (apply #'%table-session-press session "g" keys)))

(defun %display-shows-p (session text)
  (and (%table-session-find-text session :process text) t))

(defun %display-shown (session &rest texts)
  (mapcar (lambda (text) (%display-shows-p session text)) texts))

(defun %display-session-targets (session)
  (let ((composition (%table-session-composition session)))
    (nth-value
     0
     (ntop.app.presentation::resolve-selected-process-targets
      (%table-session-state session)
      (%table-session-config session)
      (ntop.app.application::%composition-current-snapshot composition)
      (ntop.app.application::application-composition-previous-process-sample
       composition)))))
