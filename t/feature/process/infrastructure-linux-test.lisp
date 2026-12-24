(in-package #:ntop.test)
  (defun %f8a-linux-fixture-root (name)
    (asdf:system-relative-pathname
     "ntop"
     (format nil "t/feature/process/fixtures/linux/~A/" name)))
  (defun %f8a-linux-capture-process-data
    (root &key threads
          (clock-ticks
            (ntop.process.infrastructure::%linux-process-clock-ticks-per-second)))
  (let* ((config
           (ntop.shared.application:make-application-config
            :process-get-threads-p threads))
         (collector
           (ntop.process.infrastructure::make-process-collector nil config))
         (data :unset)
         (reason :unset))
    (ntop.platform.linux:with-linux-root root
      (let ((ntop.process.infrastructure::*linux-process-owner-reader*
              (constantly 1000)))
        (ntop.process.infrastructure::%read-linux-process-data
       collector
       (lambda (processes signals)
         (setf data (list processes signals)))
       (lambda (unavailable-reason)
         (setf reason unavailable-reason))
       clock-ticks)))
    (values data reason)))
  (defun %f8a-linux-process-record (processes pid)
    (find pid processes
          :key #'ntop.process.domain:process-record-pid
          :test #'eql))
  (cl-weave:describe
   "Linux process collector"
   (cl-weave:it
    "collects complete values and retains records with missing optional files"
    (multiple-value-bind (data reason)
        (%f8a-linux-capture-process-data (%f8a-linux-fixture-root "complete"))
      (let* ((processes (first data))
             (complete (%f8a-linux-process-record processes 4242))
             (partial (%f8a-linux-process-record processes 4343))
             (signals (second data)))
        (cl-weave:expect reason :to-be :unset)
        (cl-weave:expect (mapcar #'ntop.process.domain:process-record-pid processes)
                         :to-equal
                         '(4242 4343))
        (cl-weave:expect (ntop.process.domain:process-record-name complete)
                         :to-equal
                         "worker")
        (cl-weave:expect (ntop.process.domain:process-record-ppid complete)
                         :to-be
                         4000)
        (cl-weave:expect
         (ntop.process.domain:process-record-cpu-time-ns complete)
         :to-be
         (floor (* 154 1000000000)
                (ntop.process.infrastructure::%linux-process-clock-ticks-per-second)))
        (cl-weave:expect
         (ntop.process.domain:process-record-resident-memory-bytes complete)
         :to-be
         (* 12 (sb-posix:getpagesize)))
        (cl-weave:expect
         (ntop.process.domain:process-record-virtual-memory-bytes complete)
         :to-be
         5242880)
        (cl-weave:expect (ntop.process.domain:process-record-read-bytes complete)
                         :to-be
                         4096)
        (cl-weave:expect (ntop.process.domain:process-record-write-bytes complete)
                         :to-be
                         8192)
        (cl-weave:expect (ntop.process.domain:process-record-uid complete)
                         :to-be
                         1000)
        (cl-weave:expect (ntop.process.domain:process-record-user-name complete)
                         :to-equal
                         "fixture-user")
        (cl-weave:expect (ntop.process.domain:process-record-command complete)
                         :to-equal
                         "/usr/bin/worker --label two words")
        (cl-weave:expect (ntop.process.domain:process-record-state complete)
                         :to-equal
                         "R")
        (cl-weave:expect
         (< (abs (- (ntop.process.domain:process-record-start-time-unix-seconds
                     complete)
                    1700009876.54d0))
            0.0001d0)
         :to-be
         t)
        (cl-weave:expect
         (ntop.process.domain:process-record-kernel-thread-p complete)
         :to-be
         nil)
        (cl-weave:expect (ntop.process.domain:process-record-threads complete)
                         :to-be-null)
        (cl-weave:expect
         (ntop.process.domain:process-record-cpu-time-ns partial)
         :to-be
         (floor (* 9 1000000000)
                (ntop.process.infrastructure::%linux-process-clock-ticks-per-second)))
        (cl-weave:expect (ntop.process.domain:process-record-command partial)
                         :to-equal
                         "partial worker")
        (cl-weave:expect (ntop.process.domain:process-record-read-bytes partial)
                         :to-be-null)
        (cl-weave:expect
         (ntop.process.domain:process-record-resident-memory-bytes partial)
         :to-be
         0)
        (cl-weave:expect
         (ntop.process.domain:process-record-virtual-memory-bytes partial)
         :to-be
         0)
        (cl-weave:expect
         (ntop.process.domain:process-record-kernel-thread-p partial)
         :to-be
         t)
        (cl-weave:expect (%f8a-linux-process-record processes 4444)
                         :to-be-null)
        (cl-weave:expect (length signals) :to-be 31)
        (cl-weave:expect
         (mapcar #'ntop.process.domain:process-signal-number signals)
         :to-equal
         (loop for number from 1 to 31 collect number))
        (cl-weave:expect
         (ntop.process.domain:process-signal-operating-system (nth 15 signals))
         :to-equal
         "Linux")
        (cl-weave:expect
         (ntop.process.domain:process-signal-name (nth 15 signals))
         :to-equal
         "SIGSTKFLT")))) (cl-weave:it
    "reads task stats only when configured"
    (multiple-value-bind (data reason)
        (%f8a-linux-capture-process-data
         (%f8a-linux-fixture-root "complete")
         :threads t)
      (let* ((processes (first data))
             (complete (%f8a-linux-process-record processes 4242))
             (threads (ntop.process.domain:process-record-threads complete)))
        (cl-weave:expect reason :to-be :unset)
        (cl-weave:expect
         (mapcar #'ntop.process.domain:process-thread-thread-id threads)
         :to-equal
         '(4242 4243))
        (cl-weave:expect
         (ntop.process.domain:process-thread-name (second threads))
         :to-equal
         "worker thread")
        (cl-weave:expect
         (ntop.process.domain:process-thread-cpu-time-ns (second threads))
         :to-be
         (floor (* 60 1000000000)
                (ntop.process.infrastructure::%linux-process-clock-ticks-per-second)))
        (cl-weave:expect
         (ntop.process.domain:process-record-threads
          (%f8a-linux-process-record processes 4343))
         :to-be-null)))) (cl-weave:it
    "maps missing and malformed proc roots to direct failure reasons"
    (multiple-value-bind (data reason)
        (%f8a-linux-capture-process-data (%f8a-linux-fixture-root "absent"))
      (cl-weave:expect data :to-be :unset)
      (cl-weave:expect reason :to-be :not-present))
    (multiple-value-bind (data reason)
        (%f8a-linux-capture-process-data
         (%f8a-linux-fixture-root "malformed"))
      (cl-weave:expect data :to-be :unset)
      (cl-weave:expect reason :to-be :read-failed))
    (cl-weave:expect
     (ntop.shared.application:normalize-collector-unavailability-reason
      :not-present)
     :to-be
     :not-present)
    (cl-weave:expect
     (ntop.shared.application:normalize-collector-unavailability-reason
      :permission-denied)
     :to-be
     :permission-denied)
    (cl-weave:expect
     (ntop.shared.application:normalize-collector-unavailability-reason
      :read-failed)
     :to-be
     :read-failed)
    (cl-weave:expect
     (ntop.shared.application:normalize-collector-unavailability-reason
      :disabled)
     :to-be
     :disabled)
    (cl-weave:expect
     (ntop.shared.application:normalize-collector-unavailability-reason
      :unsupported-platform)
     :to-be
     :unsupported-platform)
    (cl-weave:expect
     (ntop.shared.application:normalize-collector-unavailability-reason
      :private-api-unavailable)
     :to-be
     :private-api-unavailable)
    (cl-weave:expect
     (ntop.shared.application:normalize-collector-unavailability-reason
      :invalid-data)
     :to-be
     :read-failed)) (cl-weave:it
    "computes the write rate across a 0.7 second fixture interval"
    (multiple-value-bind (before before-reason)
        (%f8a-linux-capture-process-data
         (%f8a-linux-fixture-root "io-before"))
      (multiple-value-bind (after after-reason)
          (%f8a-linux-capture-process-data
           (%f8a-linux-fixture-root "io-after"))
        (let* ((previous
                 (ntop.process.domain:make-process-sample
                  :sampled-at 10.0d0
                  :processes (first before)
                  :signals (second before)))
               (current
                 (ntop.process.domain:make-process-sample
                  :sampled-at 10.7d0
                  :processes (first after)
                  :signals (second after)))
               (rate
                 (ntop.process.domain:process-write-bytes-per-second
                  previous current 4242)))
          (cl-weave:expect before-reason :to-be :unset)
          (cl-weave:expect after-reason :to-be :unset)
          (cl-weave:expect
           (ntop.process.domain:process-record-write-bytes
            (%f8a-linux-process-record (first before) 4242))
           :to-be
           2048)
          (cl-weave:expect
           (ntop.process.domain:process-record-write-bytes
            (%f8a-linux-process-record (first after) 4242))
           :to-be
           9216)
          (cl-weave:expect (< (abs (- rate 10240.0d0)) 0.001d0)
                           :to-be
                           t))))) (cl-weave:it
    "validates every target before signaling its child"
    (let* ((child (sb-ext:run-program "sleep"
                                     '("30")
                                     :search t
                                     :wait nil
                                     :input nil
                                     :output nil
                                     :error nil))
           (pid (sb-ext:process-pid child)))
      (unwind-protect
           (progn
             (cl-weave:expect
              (lambda ()
                (ntop.process.infrastructure::send-process-signal
                 (list pid 0)
                 sb-posix:sigterm))
              :to-throw 'error)
             (cl-weave:expect (sb-ext:process-alive-p child) :to-be t)
             (cl-weave:expect
              (ntop.process.infrastructure::send-process-signal
               (list pid)
               sb-posix:sigterm)
              :to-be
              t)
             (loop repeat 100
                   until (not (sb-ext:process-alive-p child))
                   do (sleep 0.01))
             (cl-weave:expect (sb-ext:process-alive-p child) :to-be nil))
        (when (sb-ext:process-alive-p child)
          (handler-case
              (sb-posix:kill pid sb-posix:sigkill)
            (sb-posix:syscall-error () nil)))
        (sb-ext:process-wait child)))))


(cl-weave:describe
 "F8a process signal permission handling"
 (cl-weave:it
  "preserves a live owned child when the send port reports permission denied"
  (let* ((child (sb-ext:run-program "sleep"
                                    '("30")
                                    :search t
                                    :wait nil
                                    :input nil
                                    :output nil
                                    :error nil))
         (pid (sb-ext:process-pid child))
         (signal
           (ntop.process.domain:make-process-signal
            :name "SIGTERM"
            :number sb-posix:sigterm
            :operating-system "Linux"))
         (sample
           (ntop.process.domain:make-process-sample
            :sampled-at 0.0d0
            :signals (list signal)))
         (state
           (ntop.process.application::make-process-termination-state
            :target-pids (list pid)))
         (selected-state nil)
         (selection-result nil)
         (config (ntop.shared.application:make-application-config)))
    (unwind-protect
         (progn
           (multiple-value-setq (selected-state selection-result)
             (ntop.process.application::select-process-signal
              state sample "SIGTERM"))
           (cl-weave:expect selection-result :to-be :selected)
           (multiple-value-bind (returned-state result)
               (ntop.process.application::send-process-termination
                selected-state
                config
                (lambda (pids number)
                  (cl-weave:expect pids :to-equal (list pid))
                  (cl-weave:expect number :to-be sb-posix:sigterm)
                  (error "permission denied: EPERM")))
             (cl-weave:expect returned-state :to-be selected-state)
             (cl-weave:expect (typep result 'error) :to-be-truthy)
             (cl-weave:expect
              (search "permission denied" (princ-to-string result))
              :to-be-truthy)
             (cl-weave:expect
              (ntop.process.application::process-termination-state-send-status
               selected-state)
              :to-be
              :pending)
             (cl-weave:expect (sb-ext:process-alive-p child) :to-be t)))
      (when (sb-ext:process-alive-p child)
        (handler-case
            (sb-posix:kill pid sb-posix:sigkill)
          (sb-posix:syscall-error () nil)))
      (sb-ext:process-wait child)))))

(defclass %f8a-process-test-clock ()
  ((outcome :initarg :outcome :reader %f8a-process-test-clock-outcome)))

(defmethod ntop.shared.domain:read-monotonic-time
    ((clock %f8a-process-test-clock) on-time on-unavailable)
  (let ((outcome (%f8a-process-test-clock-outcome clock)))
    (ecase (first outcome)
      (:time (funcall on-time (second outcome)))
      (:unavailable (funcall on-unavailable (second outcome))))))

(defclass %f8a-process-test-collector
    (ntop.process.infrastructure::process-collector)
  ((outcome :initarg :outcome :reader %f8a-process-test-collector-outcome)))

(defmethod ntop.process.infrastructure::read-process-data
    ((collector %f8a-process-test-collector) on-value on-unavailable)
  (let ((outcome (%f8a-process-test-collector-outcome collector)))
    (ecase (first outcome)
      (:value (funcall on-value (second outcome) (third outcome)))
      (:unavailable (funcall on-unavailable (second outcome))))))

(defun %linux-btm-write (root path text)
  (let ((file (merge-pathnames path root)))
    (ensure-directories-exist file)
    (with-open-file (stream file :direction :output :external-format :latin-1
                                 :if-exists :supersede)
      (write-string text stream))))

(defun %linux-btm-process (root pid comm &key (arguments nil) (rss 2) (vsize 8192))
  "Write the stat and cmdline of one process under ROOT."
  (%linux-btm-write
   root (format nil "proc/~D/stat" pid)
   (format nil "~D (~A) S 1 1 1 0 -1 0 0 0 0 0 5 5 0 0 20 0 1 0 100 ~D ~D~%"
           pid comm vsize rss))
  (%linux-btm-write
   root (format nil "proc/~D/cmdline" pid)
   (format nil "~{~A~C~}"
           (loop for argument in arguments append (list argument #\Null)))))

(defmacro %with-linux-btm-root ((root) &body body)
  `(let ((,root (merge-pathnames
                 (format nil "ntop-linux-btm-~D-~D/"
                         (sb-unix:unix-getpid) (random 1000000000))
                 (uiop:temporary-directory))))
     (unwind-protect
          (progn
            (%linux-btm-write ,root "proc/stat" (format nil "btime 1700000000~%"))
            (%linux-btm-write ,root "etc/passwd"
                              (format nil "local:x:1000:1000::/:/bin/sh~%"))
            ,@body)
       (uiop:delete-directory-tree ,root :validate t :if-does-not-exist :ignore))))

(defun %linux-btm-records (root &key (owners (constantly 1000))
                                     (names (constantly nil))
                                     collector)
  (let ((ntop.process.infrastructure::*linux-process-owner-reader* owners)
        (ntop.process.infrastructure::*linux-user-name-reader* names)
        (records :unavailable))
    (ntop.platform.linux:with-linux-root root
      (ntop.process.infrastructure::%read-linux-process-data
       (or collector
           (ntop.process.infrastructure::make-process-collector
            nil (ntop.shared.application:make-application-config)))
       (lambda (processes signals)
         (declare (ignore signals))
         (setf records processes))
       (lambda (reason) (declare (ignore reason)))
       100))
    records))

(cl-weave:describe "Linux process values as btm reads them"
  (cl-weave:it "keeps user and memory when status has lines without a value"
    (%with-linux-btm-root (root)
      (%linux-btm-process root 7 "worker" :rss 3 :vsize 4096)
      (%linux-btm-write root "proc/7/status"
                        (format nil "Uid: 1000 1000 1000 1000~%Groups:~C ~%~
                                     x86_Thread_features:~C~%" #\Tab #\Tab))
      (let ((record (first (%linux-btm-records root))))
        (cl-weave:expect
         (list (ntop.process.domain:process-record-uid record)
               (ntop.process.domain:process-record-user-name record)
               (ntop.process.domain:process-record-resident-memory-bytes record)
               (ntop.process.domain:process-record-virtual-memory-bytes record))
         :to-equal
         (list 1000 "local" (* 3 (sb-posix:getpagesize)) 4096)))))
  (cl-weave:it "takes the user from the owner of the process directory"
    (%with-linux-btm-root (root)
      (%linux-btm-process root 7 "worker")
      (let ((record
              (first
               (%linux-btm-records
                root
                :owners ntop.process.infrastructure::*linux-process-owner-reader*))))
        (cl-weave:expect
         (ntop.process.domain:process-record-uid record)
         :to-be
         (sb-posix:stat-uid
          (sb-posix:stat (namestring (merge-pathnames "proc/7/" root))))))))
  (cl-weave:it-each
      (("systemd-journal" ("/usr/lib/systemd/systemd-journald") "systemd-journald")
       ("systemd-journal" () "systemd-journal")
       ("fourteen-bytes" ("/bin/fourteen-bytes-and-more") "fourteen-bytes")
       ("NetworkManager-" ("/usr/lib/NetworkManager-dispatcher --log=/var/x")
        "NetworkManager-dispatcher")
       ("a-long-daemon-n" ("a-long-daemon-name: idle /tmp/x")
        "a-long-daemon-name")
       ("a-long-daemon-n" ("/usr/bin/") "a-long-daemon-n"))
      "names the process ~S with arguments ~S as ~A"
      (comm arguments name)
    (%with-linux-btm-root (root)
      (%linux-btm-process root 7 comm :arguments arguments)
      (cl-weave:expect
       (ntop.process.domain:process-record-name (first (%linux-btm-records root)))
       :to-equal name)))
  (cl-weave:it-each
      ((t "[kworker/0:1]") (nil "kworker/0:1"))
      "with a readable cmdline ~S shows an argumentless process as ~A"
      (readable-p command)
    (%with-linux-btm-root (root)
      (%linux-btm-process root 7 "kworker/0:1")
      (unless readable-p
        (delete-file (merge-pathnames "proc/7/cmdline" root)))
      (let ((record (first (%linux-btm-records root))))
        (cl-weave:expect
         (list (ntop.process.domain:process-record-name record)
               (ntop.process.domain:process-record-command record))
         :to-equal (list "kworker/0:1" command)))))
  (cl-weave:it "keeps a process whose name is not valid UTF-8"
    (%with-linux-btm-root (root)
      (%linux-btm-process root 7 (format nil "caf~C" (code-char #xE3)))
      (cl-weave:expect
       (mapcar #'ntop.process.domain:process-record-name (%linux-btm-records root))
       :to-equal
       (list (format nil "caf~C" (code-char #xFFFD))))))
  (cl-weave:it "asks once for each user that /etc/passwd does not list"
    (%with-linux-btm-root (root)
      (dolist (pid '(1 2 3 4))
        (%linux-btm-process root pid "worker"))
      (let* ((asked nil)
             (collector (ntop.process.infrastructure::make-process-collector
                         nil (ntop.shared.application:make-application-config)))
             (owners (lambda (pid) (case pid (1 1000) ((2 3) 5000) (t 6000))))
             (names (lambda (uid)
                      (push uid asked)
                      (and (= uid 5000) "directory-user"))))
        (flet ((user-names ()
                 (mapcar #'ntop.process.domain:process-record-user-name
                         (%linux-btm-records root :owners owners :names names
                                                  :collector collector))))
          (cl-weave:expect
           (user-names)
           :to-equal '("local" "directory-user" "directory-user" nil))
          (user-names)
          (cl-weave:expect (sort (copy-list asked) #'<) :to-equal '(5000 6000))))))
  (cl-weave:it "forgets remembered users when the cache is full"
    (let ((ntop.process.infrastructure::*linux-user-name-cache-limit* 1))
      (%with-linux-btm-root (root)
        (%linux-btm-process root 7 "worker")
        (%linux-btm-process root 8 "worker")
        (let ((collector (ntop.process.infrastructure::make-process-collector
                          nil (ntop.shared.application:make-application-config))))
          (%linux-btm-records root :owners #'identity :names (constantly "n")
                                   :collector collector)
          (cl-weave:expect
           (hash-table-count
            (ntop.process.infrastructure::%process-collector-user-names collector))
           :to-be 1))))))
