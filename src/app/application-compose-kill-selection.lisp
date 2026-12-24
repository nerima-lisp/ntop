(in-package #:ntop.app.application)

(defun %process-kill-page-size (composition state dialog)
  (ntop.process.presentation:process-termination-dialog-page-size
   dialog
   (application-composition-latest-process-sample composition)
   (or (application-composition-screen-columns composition) 80)
   (- (or (application-composition-screen-rows composition) 24)
      (if (ntop.app.domain:app-state-paused-p state) 1 0))))

(defun %enter-process-kill-digits (composition state dialog digits)
  (let ((copy (ntop.process.presentation:copy-process-termination-dialog-state dialog)))
    (ntop.process.presentation:enter-process-termination-dialog-digit
     copy
     (application-composition-latest-process-sample composition)
     (digit-char-p (char digits (1- (length digits))))
     (> (length digits) 1))
    (setf (gethash :process-kill (ntop.app.domain:app-state-widget-v-states state))
          copy)))

(defun %move-process-kill-signal (composition state dialog value)
  (let ((page-size (%process-kill-page-size composition state dialog)))
    (case value
      (:first-row (%select-process-kill-choice composition state dialog 0))
      (:last-row (%move-process-kill-selection
                  composition state dialog most-positive-fixnum page-size))
      (t (let ((movement (case value
                           (:choice-up -1)
                           (:choice-down 1)
                           (t (%process-dialog-navigation-delta value page-size)))))
           (when movement
             (%move-process-kill-selection
              composition state dialog movement page-size)))))))

(defun %process-kill-selection-action (composition state dialog value)
  "Move the kill DIALOG selection as VALUE asks and return true, or NIL for other values."
  (let ((digits (and (consp value) (eq (first value) :kill-digits) (second value))))
    (when (and dialog
               (or digits
                   (assoc value *process-dialog-navigation-rules* :test #'eq)
                   (member value '(:first-row :last-row :choice-up :choice-down
                                   :left :right)
                           :test #'eq)))
      (cond
        ((ntop.process.presentation:process-termination-dialog-simple-p dialog)
         (case value
           (:left (%select-process-kill-choice composition state dialog 0))
           (:right (%select-process-kill-choice composition state dialog 1))))
        (digits (%enter-process-kill-digits composition state dialog digits))
        (t (%move-process-kill-signal composition state dialog value)))
      t)))
