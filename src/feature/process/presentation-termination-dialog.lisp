(in-package #:ntop.process.presentation)

(defstruct
    (process-termination-dialog-state
     (:constructor %make-process-termination-dialog-state
                   (&key termination-state
                         target-identities
                         process-name
                         mode
                         selection-state))
     (:copier %copy-process-termination-dialog-state))
  termination-state
  (target-identities nil :type list)
  process-name
  mode
  error-message
  failed-pid
  pending-digit
  (selection-state (ntop.ui:make-table-state) :type ntop.ui:table-state))

(defun process-termination-dialog-simple-p (state)
  "Return true when STATE asks yes or no instead of listing signals."
  (eq (process-termination-dialog-state-mode state) :simple))

(defun %process-termination-mode (config)
  (if (or
       (ntop.shared.application:application-config-disable-advanced-kill-p
        config)
       #-unix t
       #+unix nil) :simple
    :signals))

(defun copy-process-termination-dialog-state (state)
  (let ((copy (%copy-process-termination-dialog-state state)))
    (setf (process-termination-dialog-state-selection-state copy)
          (copy-structure
           (process-termination-dialog-state-selection-state state)))
    copy))

(defun fail-process-termination-dialog (state error-message &optional failed-pid)
  "Return a copy of STATE that shows ERROR-MESSAGE for FAILED-PID.
Without FAILED-PID, the error is shown for the first target."
  (let ((copy (copy-process-termination-dialog-state state)))
    (setf (process-termination-dialog-state-error-message copy) error-message
          (process-termination-dialog-state-failed-pid copy) failed-pid)
    copy))

(defun %process-sample-signals (sample)
  (if sample
      (stable-sort
       (remove-if-not
        (lambda
          (signal)
          (let ((number (ntop.process.domain:process-signal-number signal))
                (name (ntop.process.domain:process-signal-name signal)))
            (and (integerp number)
                 (plusp number)
                 (stringp name)
                 (plusp (length name)))))
        (copy-list (ntop.process.domain:process-sample-signals sample)))
       (lambda
         (left right)
         (< (ntop.process.domain:process-signal-number left)
            (ntop.process.domain:process-signal-number right))))
    nil))

(defun %process-signal-label (signal)
  (let ((name (ntop.process.domain:process-signal-name signal)))
    (if (and (> (length name) 3) (string= "SIG" name :end2 3))
        (subseq name 3)
        name)))

(defun process-termination-dialog-choices (state sample)
  (if (eq (process-termination-dialog-state-mode state) :simple)
      '((:yes . "Yes") (:no . "No"))
    (cons (cons :cancel "0: Cancel")
          (mapcar
           (lambda
             (signal)
             (cons signal
                   (format nil
                           "~D: ~A"
                           (ntop.process.domain:process-signal-number
                            signal)
                           (%process-signal-label signal))))
           (%process-sample-signals sample)))))

(defun open-process-termination-dialog (target-pids process-name
                                                    sample
                                                    config
                                                    &optional target-identities)
  "Return a dialog that signals TARGET-PIDS. With TARGET-IDENTITIES, those of the same
processes, the dialog signals only the processes that still run when it is confirmed."
  (cond
    ((ntop.shared.application:application-config-read-only-p config)
     (values nil :read-only))
    ((null target-pids) (values nil :no-targets))
    (t
     (let* ((mode (%process-termination-mode config))
            (state
             (%make-process-termination-dialog-state
               :termination-state
               (ntop.process.application:make-process-termination-state
                 :target-pids
                 (copy-list target-pids))
               :target-identities target-identities
               :process-name
               (ntop.ui:compose-display-text (or process-name "process"))
               :mode
               mode
               :selection-state
               (ntop.ui:make-table-state)))
            (choices (process-termination-dialog-choices state sample))
            (default-index
             (if (eq mode :simple) 1
               (or
                (loop
                  for
                  choice
                  in
                  choices
                  for
                  index
                  from
                  0
                  for
                  signal
                  =
                  (car choice)
                  when
                  (and (typep signal 'ntop.process.domain:process-signal)
                       (= 15
                          (ntop.process.domain:process-signal-number
                           signal)))
                  return
                  index)
                0))))
       (setf
         (ntop.ui:table-state-selected-index
          (process-termination-dialog-state-selection-state state))
         default-index)
       (values state :opened)))))

(defun move-process-termination-dialog-selection (state sample
                                                        amount
                                                        viewport-height)
  (setf (process-termination-dialog-state-pending-digit state) nil)
  (let* ((choices (process-termination-dialog-choices state sample))
         (selection
          (process-termination-dialog-state-selection-state state)))
    (ntop.ui:move-table-selection selection
                                  amount
                                  (length choices)
                                  viewport-height)
    state))

(defun select-process-termination-dialog-choice (state sample index)
  (setf (process-termination-dialog-state-pending-digit state) nil)
  (let ((choices (process-termination-dialog-choices state sample)))
    (if (and (integerp index) (<= 0 index) (< index (length choices)))
        (progn
          (setf
            (ntop.ui:table-state-selected-index
             (process-termination-dialog-state-selection-state state))
            index)
          (values state :selected))
      (values state :unknown-choice))))

(defun %process-termination-choice-number (choice)
  (let ((value (car choice)))
    (cond
      ((eq value :cancel) 0)
      ((typep value 'ntop.process.domain:process-signal)
       (ntop.process.domain:process-signal-number value)))))

(defun enter-process-termination-dialog-digit (state sample digit continued-p)
  "Select the signal numbered DIGIT.
When CONTINUED-P is true and the digit entered before it makes the number of
another signal together with DIGIT, select that signal instead."
  (check-type digit (integer 0 9))
  (let* ((choices (process-termination-dialog-choices state sample))
         (pending (and continued-p
                       (process-termination-dialog-state-pending-digit state))))
    (flet ((choice-index (number)
             (position number choices :key #'%process-termination-choice-number)))
      (let ((combined (and pending (choice-index (+ (* 10 pending) digit)))))
        (select-process-termination-dialog-choice
         state sample (or combined (choice-index digit)))
        (unless combined
          (setf (process-termination-dialog-state-pending-digit state) digit))
        state))))

(defun %process-termination-dialog-selected-choice (state sample)
  (nth
   (ntop.ui:table-state-selected-index
    (process-termination-dialog-state-selection-state state))
   (process-termination-dialog-choices state sample)))

(defun %send-process-termination-signal (termination-state sample
                                                           signal
                                                           config
                                                           sender)
  (multiple-value-bind
    (selected-state selection-result)
    (ntop.process.application:select-process-signal termination-state
                                                    sample
                                                    (ntop.process.domain:process-signal-name
                                                     signal))
    (if (eq selection-result :selected)
        (ntop.process.application:send-process-termination selected-state
                                                           config
                                                           sender)
      (values selected-state selection-result))))

(defun %running-termination-state (state sample)
  "Return the termination state of the dialog STATE without the targets that ended."
  (let ((termination-state
          (process-termination-dialog-state-termination-state state))
        (identities (process-termination-dialog-state-target-identities state)))
    (if identities
        (ntop.process.application:update-process-termination-targets
         termination-state
         (mapcar #'car (ntop.process.domain:running-process-identities
                        identities sample)))
        termination-state)))

(defun confirm-process-termination-dialog (state sample config sender)
  (let* ((choice
          (%process-termination-dialog-selected-choice state sample))
         (termination-state (%running-termination-state state sample)))
    (cond
      ((null choice) (values termination-state :no-choice))
      ((eq (car choice) :cancel) (values termination-state :cancel))
      ((eq (car choice) :no) (values termination-state :cancel))
      ((eq (car choice) :yes)
       (let ((default-signal
              (find 15
                    (%process-sample-signals sample)
                    :key
                    #'ntop.process.domain:process-signal-number)))
         (if default-signal
             (%send-process-termination-signal termination-state
                                               sample
                                               default-signal
                                               config
                                               sender)
           (values termination-state :unknown-signal))))
      ((typep (car choice) (quote ntop.process.domain:process-signal))
       (%send-process-termination-signal termination-state
                                         sample
                                         (car choice)
                                         config
                                         sender)))))

(defun %process-termination-message (state)
  (let* ((pids
          (ntop.process.application:process-termination-state-target-pids
           (process-termination-dialog-state-termination-state state)))
         (name
          (ntop.ui:chart-truncate-text
           (process-termination-dialog-state-process-name state)
           20)))
    (if (> (length pids) 1)
        (format nil
                "Kill ~D processes with the name '~A'? Press ENTER to confirm."
                (length pids)
                name)
      (format nil
              "Kill process '~A' with PID ~D? Press ENTER to confirm."
              name
              (first pids)))))
