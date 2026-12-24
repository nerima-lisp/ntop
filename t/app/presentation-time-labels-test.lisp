(in-package #:ntop.test)

(defun %time-label-widget-series (widget)
  (let ((history (%wp12b-screen-history (list 10 20 30))))
    (ecase widget
      (:cpu (list :usage (list (ntop.ui:make-chart-series
                                :name "AVG" :samples history))))
      (:memory (list :ram-samples history
                     :ram-used-bytes 20 :ram-total-bytes 100))
      (:network (vector (%wp12b-screen-network-sample 1d0 1000 2000)
                        (%wp12b-screen-network-sample 3d0 2100 6000)))
      (:disk-io-graph
       (list :read (list (ntop.ui:make-chart-series
                          :name "disk0" :samples history))))
      (:temperature-graph
       (list (ntop.ui:make-chart-series :name "CPU" :samples history))))))

(defun %time-label-screen (widget height &rest options)
  (let ((screen (cl-tty-kit:make-screen 80 height)))
    (ntop.ui:draw-widget
     widget screen
     (ntop.ui:make-rectangle :x 0 :y 0 :width 80 :height height)
     nil
     (apply #'ntop.shared.application:make-application-config options)
     (%time-label-widget-series widget))
    (cl-tty-kit:screen-to-string screen)))

(defun %time-label-visible-p (widget height &rest options)
  (not (null (search "60s" (apply #'%time-label-screen widget height options)))))

(defstruct (%time-label-session (:constructor %make-time-label-session
                                    (composition state config clock)))
  composition state config clock)

(defun %open-time-label-session (&rest options)
  (let* ((clock (list 100d0))
         (config (apply #'ntop.shared.application:make-application-config
                        :disable-gpu-p t options))
         (composition
           (ntop.app.application:make-application-composition
            config :now (lambda () (first clock)))))
    (dolist (sampled-at '(1d0 3d0))
      (funcall
       (ntop.app.application:application-composition-on-snapshot composition)
       (%composition-test-snapshot sampled-at :cpu-usage 40d0 :memory-used 50
                                              :network-p t)))
    (%make-time-label-session
     composition
     (ntop.app.domain:make-app-state :selected-widget :cpu)
     config clock)))

(defun %time-label-session-act (session kind value)
  (funcall (ntop.app.application:application-composition-on-action
            (%time-label-session-composition session))
           (%time-label-session-state session)
           (ntop.app.domain:make-app-action :kind kind :value value)))

(defun %time-label-session-labels (session)
  (let ((composition (%time-label-session-composition session)))
    (with-output-to-string (*standard-output*)
      (funcall (ntop.app.application:application-composition-render composition)
               (%time-label-session-state session)
               (%time-label-session-config session)
               (ntop.app.application::%composition-current-snapshot composition)
               120 40 nil))
    (let ((screen (cl-tty-kit:screen-to-string
                   (ntop.app.application::application-composition-screen
                    composition))))
      (loop for label in '("45s" "60s")
            collect (loop for start = (search label screen)
                            then (search label screen :start2 (1+ start))
                          while start
                          count t)))))

(cl-weave:describe "graph time labels"
  (cl-weave:it-each
   ((:cpu) (:memory) (:network) (:disk-io-graph) (:temperature-graph))
   "shows ~A time labels from a seven-row frame as btm 0.15.0 does"
   (widget)
   (cl-weave:expect
    (list (%time-label-visible-p widget 5)
          (%time-label-visible-p widget 6)
          (%time-label-visible-p widget 6 :hide-time-p t))
    :to-equal '(nil t nil)))
  (cl-weave:it-each
   ((:cpu) (:memory) (:network) (:disk-io-graph) (:temperature-graph))
   "shows automatically hidden ~A time labels only while their timer runs"
   (widget)
   (flet ((visible-p (height running-p &rest options)
            (apply #'%time-label-visible-p widget height
                   :auto-hide-time-p t
                   :time-label-timer-running-p running-p options)))
     (cl-weave:expect
      (list (visible-p 12 nil)
            (visible-p 12 t)
            (visible-p 5 t)
            (visible-p 12 t :hide-time-p t))
      :to-equal '(nil t t nil))))
  (cl-weave:it-each
   ((:cpu) (:memory) (:network) (:disk-io-graph) (:temperature-graph))
   "drops the fraction of the second in ~A time labels"
   (widget)
   (flet ((label (window)
            (let* ((screen (%time-label-screen widget 12 :time-window-seconds window))
                   (end (search "s" screen :end2 (search "0s" screen :from-end t)
                                           :from-end t)))
              (subseq screen (- end 2) (1+ end)))))
     (cl-weave:expect (list (label 63/2) (label 31999/1000) (label 32))
                      :to-equal '("31s" "31s" "32s"))))
  (cl-weave:it "hides time labels five seconds after startup, zoom, and reset"
    (let* ((session (%open-time-label-session :auto-hide-time-p t))
           (clock (%time-label-session-clock session)))
      (flet ((labels-after (seconds)
               (incf (first clock) seconds)
               (%time-label-session-labels session)))
        (cl-weave:expect (labels-after 0) :to-equal '(0 3))
        (cl-weave:expect (labels-after 4.9d0) :to-equal '(0 3))
        (cl-weave:expect (labels-after 0.1d0) :to-equal '(0 0))
        (%time-label-session-act session :zoom :in)
        (cl-weave:expect (labels-after 0) :to-equal '(1 0))
        (cl-weave:expect (labels-after 5) :to-equal '(0 0))
        (%time-label-session-act session :zoom :out)
        (cl-weave:expect (labels-after 0) :to-equal '(0 1))
        (cl-weave:expect (labels-after 5) :to-equal '(0 0))
        (%time-label-session-act session :zoom :reset)
        (cl-weave:expect (labels-after 0) :to-equal '(0 1))
        (cl-weave:expect (labels-after 5) :to-equal '(0 0))
        (%time-label-session-act session :navigation :reset-collection)
        (dolist (sampled-at '(5d0 7d0))
          (funcall
           (ntop.app.application:application-composition-on-snapshot
            (%time-label-session-composition session))
           (%composition-test-snapshot sampled-at :cpu-usage 40d0
                                                  :memory-used 50
                                                  :network-p t)))
        (cl-weave:expect (labels-after 0) :to-equal '(0 3))
        (cl-weave:expect (labels-after 5) :to-equal '(0 0)))))
  (cl-weave:it "keeps time labels without a timer when automatic hiding is off"
    (let ((session (%open-time-label-session)))
      (incf (first (%time-label-session-clock session)) 60)
      (cl-weave:expect (%time-label-session-labels session)
                       :to-equal '(0 3)))))

(defun %running-time-label-timers (selected view)
  "Return the graphs whose labels run at startup, after five seconds, and after a zoom."
  (let* ((clock 100d0)
         (running nil)
         (composition
           (ntop.app.application:make-application-composition
            (ntop.shared.application:make-application-config)
            :now (lambda () clock)
            :draw-screen
            (lambda (target state config snapshot columns rows reasons series)
              (declare (ignore target state config snapshot columns rows reasons))
              (setf running (cdr (assoc :running-time-label-timers series))))))
         (state (ntop.app.domain:make-app-state :selected-widget selected)))
    (when view
      (setf (gethash selected (ntop.app.domain:app-state-widget-v-states state))
            view))
    (flet ((shown ()
             (%render-composition-test-instance composition state nil nil)
             (sort (copy-list running) #'string< :key #'symbol-name)))
      (list (shown)
            (progn (incf clock 5) (shown))
            (progn
              (funcall
               (ntop.app.application:application-composition-on-action composition)
               state (ntop.app.domain:make-app-action :kind :zoom :value :in))
              (shown))))))

(cl-weave:describe "graph time label timers"
  (cl-weave:it-each
      ((:gpu nil (:gpu))
       (:memory :gpu (:gpu :memory))
       (:disk-io-graph nil (:disk-io-graph))
       (:disks :disk-io-graph (:disk-io-graph))
       (:temperature-graph nil (:temperature-graph))
       (:temperature :temperature-graph (:temperature-graph)))
      "starts the ~A timer at startup and again on zoom with view ~A"
      (selected view zoomed)
    (cl-weave:expect
     (%running-time-label-timers selected view)
     :to-equal (list '(:cpu :disk-io-graph :gpu :memory :network :temperature-graph)
                     nil
                     zoomed))))
