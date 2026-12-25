(in-package #:ntop.app.infrastructure)

(define-condition terminal-unavailable (error) ()
  (:report "standard input is not a terminal")
  (:documentation "Signaled when the input has no terminal settings to change."))

(defstruct (%terminal-signals (:constructor %make-terminal-signals))
  (resize (cl-concurrent-kit:make-atomic-counter))
  (interrupt (cl-concurrent-kit:make-atomic-counter))
  (terminate (cl-concurrent-kit:make-atomic-counter))
  (hangup (cl-concurrent-kit:make-atomic-counter))
  (resume (cl-concurrent-kit:make-atomic-counter)))

#+darwin
(progn
  (sb-alien:define-alien-type
      %darwin-terminal-termios
    (sb-alien:struct termios
      (iflag sb-alien:unsigned-long)
      (oflag sb-alien:unsigned-long)
      (cflag sb-alien:unsigned-long)
      (lflag sb-alien:unsigned-long)
      (cc (sb-alien:array sb-alien:unsigned-char 20))
      (ispeed sb-alien:unsigned-long)
      (ospeed sb-alien:unsigned-long)))
  (sb-alien:define-alien-routine
      ("tcgetattr" %darwin-terminal-tcgetattr)
      sb-alien:int
    (fd sb-alien:int)
    (termios (* %darwin-terminal-termios)))
  (sb-alien:define-alien-routine
      ("tcsetattr" %darwin-terminal-tcsetattr)
      sb-alien:int
    (fd sb-alien:int)
    (actions sb-alien:int)
    (termios (* %darwin-terminal-termios))))

(defun %signal-counters (signals)
  (list (cons sb-posix:sigint (%terminal-signals-interrupt signals))
        (cons sb-posix:sigterm (%terminal-signals-terminate signals))
        (cons sb-posix:sighup (%terminal-signals-hangup signals))
        (cons sb-posix:sigwinch (%terminal-signals-resize signals))
        (cons sb-posix:sigcont (%terminal-signals-resume signals))))

#+darwin
(defun %capture-terminal-settings (fd)
  (let ((termios (sb-alien:make-alien %darwin-terminal-termios)))
    (unless (zerop (%darwin-terminal-tcgetattr fd termios))
      (sb-alien:free-alien termios)
      (error 'terminal-unavailable))
    termios))
#-darwin
(defun %capture-terminal-settings (fd)
  (handler-case (sb-posix:tcgetattr fd)
    (sb-posix:syscall-error () (error 'terminal-unavailable))))
#+darwin
(defun %try-terminal-settings (fd termios)
  "Return true when FD has TERMIOS, or false when a signal came first."
  (or (zerop (%darwin-terminal-tcsetattr fd sb-posix:tcsadrain termios))
      (unless (= (sb-alien:get-errno) sb-posix:eintr)
        (error "Unable to restore terminal settings for file descriptor ~D."
               fd))))
#-darwin
(defun %try-terminal-settings (fd termios)
  "Return true when FD has TERMIOS, or false when a signal came first."
  (handler-case (progn (sb-posix:tcsetattr fd sb-posix:tcsadrain termios) t)
    (sb-posix:syscall-error (condition)
      (unless (= (sb-posix:syscall-errno condition) sb-posix:eintr)
        (error condition)))))
(defun %restore-terminal-settings (fd termios)
  "Give FD the settings TERMIOS.
A background process is stopped here, and the signal that resumes it interrupts
the attempt."
  (loop until (%try-terminal-settings fd termios))
  ;; A zero-time input check processes Darwin PENDIN without consuming queued bytes.
  #+darwin (cl-tty-kit:fd-wait fd :input 0))
#+darwin
(defun %release-terminal-settings (termios)
  (sb-alien:free-alien termios))
#-darwin
(defun %release-terminal-settings (termios)
  (declare (ignore termios))
  nil)

(defun %install-terminal-signal-handlers (signals)
  (dolist (entry (%signal-counters signals))
    (let ((counter (cdr entry)))
      (sb-sys:enable-interrupt (car entry)
                               (lambda (signal info context)
                                 (declare (ignore signal info context))
                                 (cl-concurrent-kit:atomic-counter-incf counter))))))

(defun %restore-default-signal-handlers (signals)
  (dolist (entry (%signal-counters signals))
    (sb-sys:enable-interrupt (car entry) :default)))

(defun %pending-termination-signal (signals)
  (loop for entry in (%signal-counters signals)
        for signal = (car entry)
        for counter = (cdr entry)
        unless (member signal (list sb-posix:sigwinch sb-posix:sigcont))
        when (plusp (cl-concurrent-kit:atomic-counter-value counter))
          do (return signal)))

(defun %take-signals (counter)
  "Return true when COUNTER counted any signal, and count from zero again."
  (let ((count (cl-concurrent-kit:atomic-counter-value counter)))
    (when (plusp count)
      (cl-concurrent-kit:atomic-counter-decf counter count)
      t)))

(defun %poll-terminal-event (signals)
  (let ((terminated (%pending-termination-signal signals)))
    (if terminated
        (list :terminate terminated)
        (let ((resized-p (%take-signals (%terminal-signals-resize signals)))
              (resumed-p (%take-signals (%terminal-signals-resume signals))))
          (cond (resumed-p :resume)
                (resized-p :resize))))))

(defun %call-with-terminal-event-poller (function signals fd)
  "Call FUNCTION with a poller that puts the settings FD has now back on resume.
A shell replaces them while the process is suspended."
  (let ((settings (%capture-terminal-settings fd)))
    (unwind-protect
         (funcall function
                  (lambda ()
                    (let ((event (%poll-terminal-event signals)))
                      (when (eq event :resume)
                        (%restore-terminal-settings fd settings))
                      event)))
      (%release-terminal-settings settings))))

(defun call-with-terminal-session (function &key
                                            (output-stream *standard-output*)
                                            (fd 0))
  (let ((signals (%make-terminal-signals))
        (original-termios (%capture-terminal-settings fd)))
    (unwind-protect
        (unwind-protect
            (progn
              (%install-terminal-signal-handlers signals)
              (multiple-value-prog1
                  (unwind-protect
                      (cl-tty-kit:with-terminal-session
                       (session-output :stream
                                       output-stream
                                       :fd
                                       fd
                                       :raw-mode
                                       t
                                       :alternate-screen
                                       t
                                       :hide-cursor
                                       t
                                       :bracketed-paste
                                       t
                                       :mouse
                                       :normal
                                       :disable-line-wrap
                                       t)
                       (let ((*standard-output* session-output))
                         (%call-with-terminal-event-poller function signals fd)))
                    (%restore-terminal-settings fd original-termios))
                (let ((signal (%pending-termination-signal signals)))
                  (when signal
                    (funcall (symbol-function 'sb-sys:enable-interrupt)
                             signal :default)
                    (funcall (symbol-function 'sb-posix:kill)
                             (sb-posix:getpid) signal)))))
          (%restore-default-signal-handlers signals))
      (%release-terminal-settings original-termios))))

(defun %application-terminal-size (fd)
  (multiple-value-bind (columns rows) (cl-tty-kit:terminal-size fd)
    (if (and columns rows (plusp columns) (plusp rows))
        (values columns rows)
      (values 80 24))))

(defun %render-with-unix-time (render clock)
  (lambda (state config snapshot columns rows reasons)
    (let ((current-time-unix-seconds nil))
      (ntop.shared.domain:read-unix-time
       clock
       (lambda (time)
         (setf current-time-unix-seconds time))
       (lambda (reason)
         (declare (ignore reason))))
      (funcall render
               state
               config
               snapshot
               columns
               rows
               reasons
               current-time-unix-seconds))))

(defun %startup-app-state (config)
  (let* ((basic-p
          (ntop.shared.application:application-config-basic-p config))
         (battery-p
          (ntop.shared.application:application-config-battery-p config))
         (requested
          (ntop.shared.application:application-config-default-widget-type config))
         (selected
          (cond
            ((not (eq requested :battery)) requested)
            ((and basic-p battery-p) :battery)
            (basic-p :process)
            (battery-p :temperature)
            (t :cpu)))
         (state
          (ntop.app.domain:make-app-state
           :selected-widget selected
           :expanded-p
           (ntop.shared.application:application-config-expanded-p config)
           :basic-mode-p basic-p))
         (views (ntop.app.domain:app-state-widget-v-states state)))
    (cond
      (basic-p
       (setf (gethash :basic-table-selection views)
             (if (member selected '(:disks :temperature) :test (function eq))
                 selected
                 :process)))
      ((and battery-p (eq requested :battery))
       (setf (gethash :temperature views) :battery)))
    state))

(defun run-application (config collectors
                               clock
                               render
                               &key
                               (output-stream *standard-output*)
                               (fd 0)
                               history-stores
                               on-snapshot
                               on-action
                               on-terminal-change)
  (unless (functionp render)
    (error "RENDER must be a function."))
  (call-with-terminal-session
   (lambda (poll-terminal-event)
     (let* ((state (%startup-app-state config))
            (worker
             (start-collection-worker collectors
                                      clock
                                      (ntop.shared.application:application-config-rate-ms
                                       config)))
            (poll-size
             (lambda (loop-state timeout)
               (declare (ignore loop-state timeout))
               (%application-terminal-size fd))))
       (unwind-protect
           (call-with-terminal-input
            (lambda (poll-input)
              (ntop.app.application:run-application-loop
               state
               config
               (collection-worker-channel worker)
               poll-input
               poll-size
               (%render-with-unix-time render clock)
               :poll-signal poll-terminal-event
               :histories history-stores
               :on-snapshot on-snapshot
               :on-action on-action
               :on-terminal-change on-terminal-change))
            fd)
         (stop-collection-worker worker))))
   :output-stream
   output-stream
   :fd
   fd))
