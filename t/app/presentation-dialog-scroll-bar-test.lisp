(in-package #:ntop.test)

(defun %dialog-help-screen (height &key search-active-p (scroll-offset 0))
  (let ((screen (cl-tty-kit:make-screen 100 height)))
    (ntop.ui:draw-widget
     :help
     screen
     (ntop.ui:make-rectangle :x 0 :y 0 :width 100 :height height)
     (ntop.app.presentation::make-help-state :search-active-p search-active-p
                                             :scroll-offset scroll-offset)
     (ntop.shared.application:make-application-config)
     nil)
    screen))

(defun %dialog-column (screen x height)
  (coerce (loop for row below height
                collect (cl-tty-kit:cell-char (cl-tty-kit:screen-cell screen x row)))
          'string))

(defun %dialog-signal-screen (height signal-count &key selected-index)
  (let* ((sample (apply #'%f8b-process-sample
                        (loop for number from 1 to signal-count
                              collect (%f8b-process-signal
                                       (format nil "S~D" number) number))))
         (dialog (%f8b-opened-termination-dialog
                  '(1) "worker" sample
                  (ntop.shared.application:make-application-config)))
         (screen (cl-tty-kit:make-screen 80 height)))
    (when selected-index
      (ntop.process.presentation:select-process-termination-dialog-choice
       dialog sample selected-index))
    (%f8b-draw-termination-dialog screen 80 height dialog
                                  (ntop.shared.application:make-application-config)
                                  sample)
    screen))

(cl-weave:describe "Dialog scroll bar"
  (cl-weave:it "draws the help bar inside the right border over the whole dialog"
    (let ((column (%dialog-column (%dialog-help-screen 27) 98 27)))
      (cl-weave:expect (char column 1) :to-equal #\▲)
      (cl-weave:expect (char column 2) :to-equal #\█)
      (cl-weave:expect (char column 25) :to-equal #\▼)))
  (cl-weave:it "keeps the help bar height while searching"
    (let ((column (%dialog-column (%dialog-help-screen 27 :search-active-p t) 98 27)))
      (cl-weave:expect (char column 1) :to-equal #\▲)
      (cl-weave:expect (char column 25) :to-equal #\▼)))
  (cl-weave:it "draws no help bar when the scroll range fits in the view"
    (let ((screen (%dialog-help-screen 100)))
      (cl-weave:expect (find #\█ (cl-tty-kit:screen-to-string screen)) :to-equal nil)))
  (cl-weave:it-each
      ((0 "▲█   ▼") (10 "▲  █ ▼") (20 "▲   █▼"))
      "moves the signal list thumb to choice ~D of 21"
      (selected-index expected)
    (let* ((screen (%dialog-signal-screen 8 20 :selected-index selected-index))
           (x (position #\▲ (cl-tty-kit:screen-row-string screen 1))))
      (cl-weave:expect (subseq (%dialog-column screen x 8) 1 7)
                       :to-equal expected)
      (cl-weave:expect (cl-tty-kit:cell-char (cl-tty-kit:screen-cell screen (1+ x) 1))
                       :to-equal #\│)))
  (cl-weave:it "keeps the whole signal message beside the scroll bar"
    (let ((row (cl-tty-kit:screen-row-string (%dialog-signal-screen 12 20) 1)))
      (cl-weave:expect
       (not (null (search "Kill process 'worker' with PID 1? Press ENTER to confirm. " row)))
       :to-be t)
      (cl-weave:expect (subseq row 78) :to-equal "▲│")))
  (cl-weave:it "draws no signal bar when every choice fits"
    (let ((screen (%dialog-signal-screen 30 3)))
      (cl-weave:expect (find #\█ (cl-tty-kit:screen-to-string screen)) :to-equal nil))))
