(in-package #:ntop.test)

(defstruct (%kill-session (:constructor %make-kill-session
                              (composition state config
                               &aux (keymap
                                     (ntop.app.application:make-application-keymap-state)))))
  composition state config keymap (clock 0d0) sent quit-p)

(defun %open-kill-session (&key simple-p (signal-numbers (loop for n from 1 to 31 collect n))
                                (columns 80) (rows 24))
  (let* ((config (ntop.shared.application:make-application-config
                  :disable-advanced-kill-p simple-p))
         (session nil)
         (composition
           (ntop.app.application:make-application-composition
            config
            :process-signal-sender
            (lambda (pids number)
              (push (list pids number) (%kill-session-sent session))
              t)))
         (sample
           (ntop.process.domain:make-process-sample
            :sampled-at 1d0
            :signals (loop for number in signal-numbers
                           collect (%f8b-process-signal
                                    (format nil "SIGS~D" number) number)))))
    (setf (ntop.app.application::application-composition-latest-process-sample
           composition)
          sample
          (ntop.app.application::application-composition-screen-columns composition)
          columns
          (ntop.app.application::application-composition-screen-rows composition)
          rows
          session
          (%make-kill-session
           composition
           (%d-kill-state
            (ntop.process.presentation:open-process-termination-dialog
             '(42) "worker" sample config))
           config))
    session))

(defun %kill-session-press (session &rest keys)
  "Press KEYS 0.1 seconds apart; a number in KEYS waits for that many seconds."
  (dolist (key keys session)
    (if (numberp key)
        (incf (%kill-session-clock session) key)
        (let ((actions nil)
              (state (%kill-session-state session)))
          (ntop.app.application:dispatch-application-input
           (%kill-session-keymap session)
           (ntop.ui:make-input-meaning :kind :key :key key)
           (ntop.app.application::%input-context-for-state
            state (%kill-session-config session))
           (lambda (action) (push action actions))
           (constantly nil)
           :now (incf (%kill-session-clock session) 0.1d0))
          (dolist (action (reverse actions))
            (when (eq (ntop.app.domain:app-action-kind action) :quit)
              (setf (%kill-session-quit-p session) t))
            (funcall (ntop.app.application:application-composition-on-action
                      (%kill-session-composition session))
                     state action))))))

(defun %kill-session-choice (session)
  "Return the text of the selected choice."
  (let ((dialog (gethash :process-kill
                         (ntop.app.domain:app-state-widget-v-states
                          (%kill-session-state session)))))
    (cdr (nth (ntop.ui:table-state-selected-index
               (ntop.process.presentation::process-termination-dialog-state-selection-state
                dialog))
              (ntop.process.presentation::process-termination-dialog-choices
               dialog
               (ntop.app.application::application-composition-latest-process-sample
                (%kill-session-composition session)))))))

(cl-weave:describe "Keys in the kill dialog"
  (cl-weave:it "sends the signal that the number keys selected"
    (loop for number from 1 to 31
          for session = (%open-kill-session)
          do (apply #'%kill-session-press session
                    (map 'list #'string (princ-to-string number)))
             (cl-weave:expect (%kill-session-choice session)
                              :to-equal (format nil "~D: S~D" number number))
             (%kill-session-press session "Enter")
             (cl-weave:expect (%kill-session-sent session)
                              :to-equal (list (list '(42) number)))))
  (cl-weave:it "sends the signal that the arrow keys selected"
    (loop for steps from 1 to 31
          for session = (%open-kill-session)
          do (%kill-session-press session "Home")
             (loop repeat steps do (%kill-session-press session "j"))
             (cl-weave:expect (%kill-session-choice session)
                              :to-equal (format nil "~D: S~D" steps steps))
             (%kill-session-press session "Enter")
             (cl-weave:expect (%kill-session-sent session)
                              :to-equal (list (list '(42) steps)))))
  (cl-weave:it "sends nothing for choice 0"
    (let ((session (%open-kill-session)))
      (%kill-session-press session "0")
      (cl-weave:expect (%kill-session-choice session) :to-equal "0: Cancel")
      (%kill-session-press session "Enter")
      (cl-weave:expect (%kill-session-sent session) :to-equal nil)))
  (cl-weave:it-each
      ((("1" "5") "15: S15")
       (("1" 1.5d0 "5") "5: S5")
       (("1" "j" "5") "5: S5")
       (("9" "9") "9: S9")
       (("9" "1" "2") "12: S12")
       (("1" "5" "3") "3: S3"))
      "reads the number keys ~S as btm 0.15.0 does"
      (keys expected)
    (cl-weave:expect
     (%kill-session-choice (apply #'%kill-session-press (%open-kill-session) keys))
     :to-equal expected))
  (cl-weave:it "keeps the selection when no signal has the entered number"
    (let ((session (%open-kill-session :signal-numbers '(9 15))))
      (%kill-session-press session "7")
      (cl-weave:expect (%kill-session-choice session) :to-equal "15: S15")
      (%kill-session-press session 2 "9" "Enter")
      (cl-weave:expect (%kill-session-sent session) :to-equal '(((42) 9)))))
  (cl-weave:it-each
      ((("Home") "0: Cancel") (("g" "g") "0: Cancel")
       (("End") "31: S31") (("G") "31: S31")
       (("Up") "14: S14") (("Down") "16: S16")
       (("PageUp") "0: Cancel") (("Home" "PageDown") "21: S21"))
      "moves the signal selection with ~S"
      (keys expected)
    (cl-weave:expect
     (%kill-session-choice (apply #'%kill-session-press (%open-kill-session) keys))
     :to-equal expected))
  (cl-weave:it-each
      ((() "No" nil) (("h") "Yes" (((42) 15))) (("Left") "Yes" (((42) 15)))
       (("h" "l") "No" nil) (("Left" "Right") "No" nil)
       (("j" "k" "Home" "0" "1" "PageUp") "No" nil))
      "chooses between Yes and No with ~S"
      (keys expected sent)
    (let ((session (%open-kill-session :simple-p t)))
      (apply #'%kill-session-press session keys)
      (cl-weave:expect (%kill-session-choice session) :to-equal expected)
      (%kill-session-press session "Enter")
      (cl-weave:expect (%kill-session-sent session) :to-equal sent)))
  (cl-weave:it "pages by the rows left above the status line while frozen"
    (let ((session (%open-kill-session)))
      (setf (ntop.app.domain:app-state-paused-p (%kill-session-state session)) t)
      (%kill-session-press session "Home" "PageDown")
      (cl-weave:expect (%kill-session-choice session) :to-equal "20: S20")))
  (cl-weave:it "quits with q and sends nothing"
    (let ((session (%kill-session-press (%open-kill-session) "q")))
      (cl-weave:expect (%kill-session-quit-p session) :to-be t)
      (cl-weave:expect (%kill-session-sent session) :to-equal nil))))
