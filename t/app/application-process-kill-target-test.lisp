(in-package #:ntop.test)

(defun %kill-target-collect (session sampled-at processes &key (draw-p t))
  "Take a sample of PROCESSES, a list of (pid name start &optional usage), and draw it
when DRAW-P. The usage falls from 90 percent unless it is given."
  (funcall (ntop.app.application:application-composition-on-snapshot
            (%table-session-composition session))
           (ntop.app.domain:make-collection-snapshot
            :sampled-at sampled-at
            :process-sample
            (ntop.process.domain:make-process-sample
             :sampled-at sampled-at
             :signals (list (ntop.process.domain:make-process-signal
                             :number 15 :name "TERM"))
             :processes
             (loop for (pid name start . given-usage) in processes
                   for falling-usage downfrom 90d0
                   for usage = (if given-usage (first given-usage) falling-usage)
                   collect (ntop.process.domain:make-process-record
                            :pid pid :ppid 0 :name name
                            :command (format nil "/bin/~A" name)
                            :ps-fallback-cpu-percent usage
                            :start-time-unix-seconds start)))))
  (when draw-p
    (%render-table-session session)))

(defparameter *kill-target-processes*
  '((10 "alpha" 100) (11 "beta" 110) (12 "beta" 120) (13 "gamma" 130)))

(defun %open-kill-target-session (&key grouped-p sender command-p columns)
  "Draw four processes, busiest first, with the first selected."
  (let* ((config (ntop.shared.application:make-application-config
                  :theme :default :process-default-grouped-p grouped-p
                  :process-show-command-p command-p :process-columns columns))
         (session (%make-table-session
                   (ntop.app.application:make-application-composition
                    config
                    :process-signal-sender
                    (or sender (lambda (pids signal)
                                 (declare (ignore pids signal))
                                 (error "No signal is expected."))))
                   (ntop.app.domain:make-app-state)
                   config 160 48)))
    (%kill-target-collect session 1d0 *kill-target-processes*)
    (%table-session-focus session :process)))

(defun %kill-target-act (session kind value)
  (funcall (ntop.app.application:application-composition-on-action
            (%table-session-composition session))
           (%table-session-state session)
           (ntop.app.domain:make-app-action :kind kind :value value)))

(defun %kill-target-dialog (session)
  (gethash :process-kill (%table-session-states session)))

(defun %kill-target-keys-undrawn (session &rest keys)
  "Press KEYS in quick succession with no draw between them."
  (let ((state (%table-session-state session))
        (keymap (ntop.app.application:make-application-keymap-state)))
    (dolist (key keys)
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
       :now (incf (%table-session-clock session) 1/10)))))

(defun %kill-target-dialog-pids (session)
  "Return the pids that the open kill dialog of SESSION would signal."
  (let ((dialog (%kill-target-dialog session)))
    (and dialog
         (ntop.process.application:process-termination-state-target-pids
          (ntop.process.presentation::process-termination-dialog-state-termination-state
           dialog)))))

(defun %kill-target-open (session)
  "Ask for the kill dialog and return the pids it would signal."
  (%kill-target-act session :dialog :process-kill)
  (%kill-target-dialog-pids session))

(defun %kill-target-click-undrawn (session row)
  (let ((rectangle
          (ntop.ui:clickable-area-rectangle
           (find row (%table-session-areas-in session :process :select-row)
                 :key #'ntop.ui:clickable-area-value))))
    (%kill-target-act session :select
                      (list :pointer :table-cell
                            (ntop.ui:rectangle-x rectangle)
                            (ntop.ui:rectangle-y rectangle)))))

(defun %kill-target-select-beta-group (session)
  "Choose the group of the two beta processes, which is drawn first."
  (%table-session-press session #\k)
  (cl-weave:expect (%row-walk-selected session) :to-equal '(:group :name "beta")))

(cl-weave:describe
 "kill target of input that arrives before the next draw"
 (cl-weave:it
  "stays on the drawn row whatever the keys changed"
  (dolist (keys '((#\I) (#\n) (#\m) (#\p) (#\P) (#\t) ("Tab")))
    (let ((session (%open-kill-target-session)))
      (%table-session-press session #\j)
      (apply #'%row-walk-undrawn session keys)
      (cl-weave:expect (%kill-target-open session) :to-equal '(11)))))
 (cl-weave:it
  "stays on every process of the drawn group"
  (dolist (keys '(() (#\I) (#\P) (#\t) ("Tab")))
    (let ((session (%open-kill-target-session :grouped-p t)))
      (%kill-target-select-beta-group session)
      (apply #'%row-walk-undrawn session keys)
      (cl-weave:expect (sort (copy-list (%kill-target-open session)) #'<)
                       :to-equal '(11 12)))))
 (cl-weave:it
  "stays on the drawn row when a search leaves it out"
  (let ((session (%open-kill-target-session)))
    (%kill-target-act session :search '(:process "gamma"))
    (cl-weave:expect (%kill-target-open session) :to-equal '(10))))
 (cl-weave:it
  "follows a movement over the drawn rows"
  (let ((session (%open-kill-target-session)))
    (%row-walk-undrawn session #\j #\j)
    (cl-weave:expect (%kill-target-open session) :to-equal '(12))))
 (cl-weave:it
  "is nothing after a movement over rows that were not drawn"
  (dolist (keys '((#\I #\j) (#\I #\j #\I #\j)))
    (let ((session (%open-kill-target-session)))
      (apply #'%row-walk-undrawn session keys)
      (cl-weave:expect (%kill-target-open session) :to-equal nil)
      (cl-weave:expect
       (ntop.app.domain:app-state-active-dialog (%table-session-state session))
       :to-be nil)
      (%render-table-session session)
      (cl-weave:expect (list :pid (first (%kill-target-open session)))
                       :to-equal (%row-walk-selected session)))))
 (cl-weave:it
  "is the clicked row of the drawn table"
  (dolist (keys '(() (#\I) (#\I #\j)))
    (let ((session (%open-kill-target-session)))
      (apply #'%row-walk-undrawn session keys)
      (%kill-target-click-undrawn session 2)
      (cl-weave:expect (%kill-target-open session) :to-equal '(12)))))
 (cl-weave:it
  "is nothing when no screen has shown the process table"
  (let ((session (%open-kill-target-session)))
    (remhash :process-shown-rows (%table-session-states session))
    (cl-weave:expect (%kill-target-open session) :to-equal nil))))

(cl-weave:describe
 "kill target that ended"
 (cl-weave:it
  "is not replaced by another process while the screen is paused"
  (loop for (processes expected)
          in '((((11 "beta" 110) (12 "beta" 120)) nil)
               (((10 "reused" 900) (11 "beta" 110)) nil)
               (((10 "alpha" 101) (11 "beta" 110)) (10)))
        do (let ((session (%open-kill-target-session)))
             (%table-session-press session #\f)
             (%kill-target-collect session 2d0 processes)
             (cl-weave:expect (%kill-target-open session) :to-equal expected))))
 (cl-weave:it
  "is not replaced when the pause ends before the kill"
  (let ((session (%open-kill-target-session)))
    (%table-session-press session #\f)
    (%kill-target-collect session 2d0 '((11 "beta" 110) (12 "beta" 120)))
    (%row-walk-undrawn session #\f)
    (cl-weave:expect (%kill-target-open session) :to-equal nil)))
 (cl-weave:it
  "is not replaced by a row that the kill dialog covered"
  (loop for (processes keys)
          in '((((11 "beta" 110) (12 "beta" 120)) ("Escape" "F9"))
               (((11 "beta" 110) (12 "beta" 120)) ("Escape" "d" "d"))
               (((10 "alpha" 100) (12 "beta" 120) (13 "gamma" 130))
                ("Escape" "j" "F9"))
               (((10 "alpha" 100) (13 "gamma" 130) (11 "beta" 110))
                ("Escape" "j" "F9")))
        do (let ((session (%open-kill-target-session)))
             (%kill-target-keys-undrawn session "F9")
             (cl-weave:expect (%kill-target-dialog-pids session) :to-equal '(10))
             (%render-table-session session)
             (%kill-target-collect session 2d0 processes)
             (%kill-target-keys-undrawn session (first keys))
             (cl-weave:expect (%kill-target-dialog session) :to-be nil)
             (apply #'%kill-target-keys-undrawn session (rest keys))
             (cl-weave:expect (%kill-target-dialog-pids session) :to-equal nil))))
 (cl-weave:it
  "gets no signal when its error message covered the table"
  (let* ((sent nil)
         (session (%open-kill-target-session
                   :sender (lambda (pids signal)
                             (push (list pids signal) sent)
                             t))))
    (%kill-target-keys-undrawn session "F9")
    (%render-table-session session)
    (%kill-target-collect session 2d0 '((11 "beta" 110) (12 "beta" 120)))
    (%kill-target-keys-undrawn session "Enter")
    (%render-table-session session)
    (%kill-target-keys-undrawn session "Enter")
    (cl-weave:expect (%kill-target-dialog session) :to-be nil)
    (%kill-target-keys-undrawn session "F9" "Enter")
    (cl-weave:expect sent :to-equal nil)
    (cl-weave:expect (%kill-target-dialog session) :to-be nil)))
 (cl-weave:it
  "is the next drawn row after a row aged out of a search behind help"
  (let ((session (%open-kill-target-session)))
    (%kill-target-collect session 2d0
                          '((10 "alpha" 901) (11 "beta" 950) (12 "beta" 960)
                            (13 "gamma" 970))
                          :draw-p nil)
    (%table-session-press session "/")
    (apply #'%table-session-press session (map 'list #'string "time < 100s"))
    (%table-session-press session "Enter")
    (%render-table-session session 1000)
    (%kill-target-keys-undrawn session #\j #\k)
    (%render-table-session session 1000)
    (cl-weave:expect (%row-walk-selected session) :to-equal '(:pid 10))
    (%kill-target-keys-undrawn session "?")
    (cl-weave:expect
     (ntop.app.domain:app-state-active-dialog (%table-session-state session))
     :to-be :help)
    (%render-table-session session 1006)
    (%kill-target-keys-undrawn session "Escape" "j" "F9")
    (cl-weave:expect (%kill-target-dialog-pids session) :to-equal '(11))))
 (cl-weave:it
  "is not replaced by the row that help covered"
  (let ((session (%open-kill-target-session)))
    (%table-session-press session "?")
    (%kill-target-collect session 2d0 '((11 "beta" 110) (12 "beta" 120)))
    (%row-walk-undrawn session "Escape")
    (cl-weave:expect
     (ntop.app.domain:app-state-active-dialog (%table-session-state session))
     :to-be nil)
    (cl-weave:expect (%kill-target-open session) :to-equal nil)
    (%render-table-session session)
    (cl-weave:expect (%kill-target-open session) :to-equal '(11))))
 (cl-weave:it
  "leaves the rest of its group"
  (let ((session (%open-kill-target-session :grouped-p t)))
    (%table-session-press session #\f)
    (%kill-target-select-beta-group session)
    (%kill-target-collect session 2d0 '((11 "reused" 900) (12 "beta" 120)))
    (cl-weave:expect (%kill-target-open session) :to-equal '(12))))
 (cl-weave:it
  "gets no signal when its pid is reused while the dialog is open"
  (let ((session (%open-kill-target-session)))
    (cl-weave:expect (%kill-target-open session) :to-equal '(10))
    (%kill-target-collect session 2d0 '((10 "reused" 900) (11 "beta" 110)))
    (%kill-target-act session :process-terminate :confirm)
    (cl-weave:expect
     (ntop.process.presentation:process-termination-dialog-state-error-message
      (%kill-target-dialog session))
     :to-equal "Error code 3 - the target process did not exist.")))
 (cl-weave:it
  "names the process that failed when a group cannot be signalled"
  (let ((session
          (%open-kill-target-session
           :grouped-p t
           :sender (lambda (pids signal-number)
                     (declare (ignore signal-number))
                     (error 'ntop.process.application:process-signal-failure
                            :pid (second pids) :reason "Error code 3 - gone.")))))
    (%kill-target-select-beta-group session)
    (cl-weave:expect (%kill-target-open session) :to-equal '(11 12))
    (%kill-target-act session :process-terminate :confirm)
    (%render-table-session session)
    (cl-weave:expect
     (loop for row below (cl-tty-kit:screen-height (%table-session-screen session))
             thereis (search "Failed to kill process beta (12):"
                             (cl-tty-kit:screen-row-string
                              (%table-session-screen session) row)))
     :to-be-truthy)))
 (cl-weave:it
  "leaves the running processes to be signalled"
  (let* ((sent nil)
         (session (%open-kill-target-session
                   :grouped-p t
                   :sender (lambda (pids signal)
                             (push (list pids signal) sent)
                             t))))
    (%kill-target-select-beta-group session)
    (cl-weave:expect (length (%kill-target-open session)) :to-equal 2)
    (%kill-target-collect session 2d0 '((10 "alpha" 100) (12 "beta" 120)))
    (%kill-target-act session :process-terminate :confirm)
    (cl-weave:expect sent :to-equal '(((12) 15)))
    (cl-weave:expect (%kill-target-dialog session) :to-be nil))))

(defun %kill-target-shows-p (session text)
  "Return true when a line of the screen of SESSION holds TEXT."
  (%render-table-session session)
  (let ((screen (%table-session-screen session)))
    (loop for row below (cl-tty-kit:screen-height screen)
            thereis (and (search text (cl-tty-kit:screen-row-string screen row)) t))))

(cl-weave:describe
 "name in the kill dialog"
 (cl-weave:it-each
     ((nil nil nil (10) "Kill process 'alpha' with PID 10?")
      (t nil nil (10) "Kill process '/bin/alpha' with PID 10?")
      (nil t nil (11 12) "Kill 2 processes with the name 'beta'?")
      (t t nil (11 12) "Kill 2 processes with the name '/bin/beta'?")
      (t nil (:pid-or-count :cpu) (10) "Kill process 'alpha' with PID 10?"))
     "is the one the table shows, commands ~A, grouped ~A, columns ~A"
     (command-p grouped-p columns pids message)
   (let ((session (%open-kill-target-session
                   :command-p command-p :grouped-p grouped-p :columns columns)))
     (%table-session-press session #\k)
     (cl-weave:expect (sort (copy-list (%kill-target-open session)) #'<)
                      :to-equal pids)
     (cl-weave:expect (%kill-target-shows-p session message) :to-be t)))
 (cl-weave:it
  "follows the switch between names and commands"
  (let ((session (%open-kill-target-session)))
    (%table-session-press session #\P)
    (%kill-target-open session)
    (cl-weave:expect
     (%kill-target-shows-p session "Kill process '/bin/alpha' with PID 10?")
     :to-be t)))
 (cl-weave:it
  "is the command in the error too"
  (let ((session
          (%open-kill-target-session
           :command-p t
           :sender (lambda (pids signal-number)
                     (declare (ignore signal-number))
                     (error 'ntop.process.application:process-signal-failure
                            :pid (first pids) :reason "Error code 3 - gone.")))))
    (%kill-target-open session)
    (%kill-target-act session :process-terminate :confirm)
    (cl-weave:expect
     (%kill-target-shows-p session "Failed to kill process /bin/alpha (10):")
     :to-be t))))
