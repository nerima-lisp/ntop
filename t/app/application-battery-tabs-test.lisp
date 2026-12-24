(in-package #:ntop.test)

(defun %battery-session-receive (session count)
  "Store a sample of COUNT batteries without drawing it."
  (funcall (ntop.app.application:application-composition-on-snapshot
            (%table-session-composition session))
           (ntop.app.domain:make-collection-snapshot
            :sampled-at (incf (%table-session-clock session) 4d0)
            :battery-sample
            (%battery-test-sample
             (loop for index below count
                   collect (%battery-test-device :charge (+ 11 (* 11 index))))))))

(defun %battery-session-collect (session count)
  (%battery-session-receive session count)
  (%render-table-session session))

(defun %battery-session (count mode)
  "Open a session whose focused battery view shows COUNT batteries in MODE."
  (let* ((basic-p (eq mode :basic))
         (session
           (%open-table-session
            (if basic-p :battery :temperature)
            :basic-p basic-p :columns 220
            :config (ntop.shared.application:make-application-config
                     :theme :default :battery-p t :basic-p basic-p))))
    (unless basic-p
      (setf (gethash :temperature (%table-session-states session)) :battery))
    (%battery-session-collect session count)
    (when (eq mode :expanded)
      (%table-session-press session "e"))
    session))

(defun %battery-session-shown (session)
  "Return the number of the highlighted tab and the number of the shown charge."
  (flet ((shown (count test)
           (loop for index below count
                 when (funcall test index)
                   collect index)))
    (list (shown 3 (lambda (index)
                     (%table-session-highlighted-p
                      session :temperature (format nil "Battery ~D" index))))
          (shown 3 (lambda (index)
                     (%table-session-find-text
                      session :temperature
                      (format nil "~D%]" (+ 11 (* 11 index)))))))))

(cl-weave:describe "Battery tabs like btm 0.15.0"
  (cl-weave:it-each
      ((2 :default) (3 :default) (2 :basic) (3 :basic) (2 :expanded) (3 :expanded))
      "moves through ~D batteries with the arrow keys and stops at both ends, ~A"
      (count mode)
    (let ((session (%battery-session count mode))
          (last-index (1- count)))
      (flet ((shown-after (key)
               (%battery-session-shown (%table-session-press session key))))
        (cl-weave:expect (shown-after "Left") :to-equal '((0) (0)))
        (loop for index from 1 to last-index
              do (cl-weave:expect (shown-after "Right")
                                  :to-equal (list (list index) (list index))))
        (cl-weave:expect (shown-after "Right")
                         :to-equal (list (list last-index) (list last-index)))
        (cl-weave:expect (shown-after "Left")
                         :to-equal (list (list (1- last-index))
                                         (list (1- last-index)))))))
  (cl-weave:it-each
      ((:default) (:basic) (:expanded))
      "shows the clicked battery and focuses its view, ~A"
      (mode)
    (let ((session (%battery-session 3 mode)))
      (when (eq mode :default)
        (%table-session-focus session :process))
      (dolist (index '(2 0 1))
        (%table-session-click session :temperature :battery-tab index)
        (cl-weave:expect (%battery-session-shown session)
                         :to-equal (list (list index) (list index))))
      (cl-weave:expect
       (first (%table-session-focus-id session))
       :to-be (if (eq mode :basic) :battery :temperature))))
  (cl-weave:it-each
      ((1 :default) (2 :default) (2 :expanded))
      "leaves the view of ~D batteries with v, ~A"
      (count mode)
    (let ((session (%battery-session count mode)))
      (cl-weave:expect
       (gethash :temperature (%table-session-states session)) :to-be :battery)
      (%table-session-press session "v")
      (cl-weave:expect
       (gethash :temperature (%table-session-states session)) :to-be nil)))
  (cl-weave:it "keeps the only battery"
    (let ((session (%battery-session 1 :default)))
      (%table-session-press session "Right")
      (%battery-session-collect session 2)
      (cl-weave:expect (%battery-session-shown session) :to-equal '((0) (0)))))
  (cl-weave:it "shows the last battery left when batteries disappear"
    (let ((session (%battery-session 3 :default)))
      (%table-session-press session "Right" "Right")
      (%battery-session-collect session 2)
      (cl-weave:expect (%battery-session-shown session) :to-equal '((1) (1)))
      (%table-session-press session "Left")
      (cl-weave:expect (%battery-session-shown session) :to-equal '((0) (0)))))
  (cl-weave:it "moves from the last battery left when a key arrives before the next frame"
    (let ((session (%battery-session 3 :default)))
      (%table-session-press session "Right" "Right")
      (%battery-session-receive session 2)
      (%table-session-press session "Left")
      (cl-weave:expect (%battery-session-shown session) :to-equal '((0) (0)))))
  (cl-weave:it "keeps the battery while help is open or another widget has the focus"
    (let ((session (%battery-session 2 :default)))
      (%table-session-press session "?" "Right" "Escape")
      (cl-weave:expect (%battery-session-shown session) :to-equal '((0) (0)))
      (%table-session-focus session :disks)
      (%table-session-press session "Right")
      (cl-weave:expect (%battery-session-shown session) :to-equal '((0) (0)))))
  (cl-weave:it "leaves a focused basic battery for a clicked section or table name"
    (let ((session (%battery-session 2 :basic)))
      (%panel-session-click-widget session :cpu)
      (cl-weave:expect (first (%table-session-focus-id session)) :to-be :cpu))
    (let ((session (%battery-session 2 :basic)))
      (%session-click-area session :basic-table-arrow -1)
      (cl-weave:expect (first (%table-session-focus-id session))
                       :to-be :temperature))))
