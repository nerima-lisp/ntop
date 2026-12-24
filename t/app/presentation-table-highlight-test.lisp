(in-package #:ntop.test)

(cl-weave:describe "Unfocused table highlight"
  (cl-weave:it-each
      ((:process "proc00") (:disks "disk00") (:temperature "sensor00"))
      "highlights ~A only while it has the focus"
      (widget text)
    (let ((session (%open-table-session widget)))
      (cl-weave:expect (%table-session-highlighted-p session widget text)
                       :to-be t)
      (%table-session-focus session (if (eq widget :disks) :process :disks))
      (cl-weave:expect (not (null (%table-session-find-text session widget text)))
                       :to-be t)
      (cl-weave:expect (%table-session-highlighted-p session widget text)
                       :to-be nil)))
  (cl-weave:it "highlights the CPU list with and without the focus"
    (let ((session (%open-table-session :cpu-legend)))
      (cl-weave:expect (%table-session-highlighted-p session :cpu-legend "All")
                       :to-be t)
      (dolist (widget '(:cpu :disks :process))
        (%table-session-focus session widget)
        (cl-weave:expect (%table-session-highlighted-p session :cpu-legend "All")
                         :to-be t))))
  (cl-weave:it-each
      (("/") ("s"))
      "treats Processes as unfocused after ~A unless it is expanded"
      (key)
    (let ((session (%open-table-session :process)))
      (%table-session-press session key)
      (cl-weave:expect
       (not (null (%table-session-find-text session :process "proc00")))
       :to-be t)
      (cl-weave:expect (%table-session-highlighted-p session :process "proc00")
                       :to-be nil))
    (let ((session (%open-table-session :process)))
      (%table-session-press session "e" key)
      (cl-weave:expect (%table-session-highlighted-p session :process "proc00")
                       :to-be t)))
  (cl-weave:it "highlights only the selected battery tab with and without the focus"
    (let ((session (%open-table-session :temperature)))
      (setf (gethash :temperature (%table-session-states session)) :battery
            (gethash :battery (%table-session-states session))
            (ntop.ui:make-table-state :selected-index 1))
      (funcall (ntop.app.application:application-composition-on-snapshot
                (%table-session-composition session))
               (ntop.app.domain:make-collection-snapshot
                :sampled-at 4d0
                :battery-sample
                (%battery-test-sample
                 (list (%battery-test-device) (%battery-test-device)))))
      (dolist (focus '(:temperature :disks :process))
        (%table-session-focus session focus)
        (loop for (text highlighted-p) in '(("Battery 0" nil) ("Battery 1" t)
                                            ("Rate" nil) ("State" nil)
                                            ("Health" nil))
              do (cl-weave:expect
                  (not (null (%table-session-find-text session :temperature text)))
                  :to-be t)
                 (cl-weave:expect
                  (%table-session-highlighted-p session :temperature text)
                  :to-be highlighted-p)))))
  (cl-weave:it "keeps the basic Disks and Temperatures rows highlighted"
    (loop for (widget text) in '((:disks "disk00") (:temperature "sensor00"))
          do (cl-weave:expect
              (%table-session-highlighted-p
               (%open-table-session widget :basic-p t) widget text)
              :to-be t))))
