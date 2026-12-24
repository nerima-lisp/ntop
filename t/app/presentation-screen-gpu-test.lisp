(in-package #:ntop.test)

(defun %gpu-screen-device (usage used-gib &key total-gib (capacity-p t))
  (ntop.gpu.domain:make-gpu-device
   :name "AGXAcceleratorG16X"
   :usage-percent usage
   :memory-used-bytes (and used-gib (%gpu-test-bytes used-gib))
   :memory-total-bytes (and total-gib (%gpu-test-bytes total-gib))
   :memory-total-capacity-p capacity-p))

(defun %gpu-screen-snapshot (sampled-at devices)
  (ntop.app.domain:make-collection-snapshot
   :sampled-at sampled-at
   :memory-sample
   (ntop.memory.domain:make-memory-sample
    :sampled-at sampled-at
    :ram-used-bytes (%gpu-test-bytes 1095/10)
    :ram-total-bytes (%gpu-test-bytes 128)
    :swap-used-bytes (%gpu-test-bytes 58/10)
    :swap-total-bytes (%gpu-test-bytes 7))
   :gpu-sample
   (when devices
     (ntop.gpu.domain:make-gpu-sample :sampled-at sampled-at :devices devices))))

(defun %gpu-screen-rows (columns rows devices
                         &key (config (ntop.shared.application:make-application-config))
                           view (final-devices devices))
  (let ((composition (ntop.app.application:make-application-composition config))
        (state (ntop.app.domain:make-app-state))
        (snapshots (list (%gpu-screen-snapshot 1d0 devices)
                         (%gpu-screen-snapshot 2d0 final-devices))))
    (when view
      (setf (gethash :memory (ntop.app.domain:app-state-widget-v-states state))
            view))
    (dolist (snapshot snapshots)
      (funcall (ntop.app.application:application-composition-on-snapshot composition)
               snapshot))
    (let ((*standard-output* (make-broadcast-stream)))
      (funcall (ntop.app.application:application-composition-render composition)
               state config (second snapshots) columns rows nil))
    (let ((screen (ntop.app.application::application-composition-screen composition)))
      (loop for row below rows
            collect (cl-tty-kit:screen-row-string screen row)))))

(defun %gpu-screen-contains-p (text rows)
  (some (lambda (row) (not (null (search text row)))) rows))

(defun %gpu-screen-mac-device (&optional (usage 33) (used-gib 27/10))
  (%gpu-screen-device usage used-gib :total-gib 4 :capacity-p nil))

(defun %gpu-legend-config (position)
  (let ((config (ntop.shared.application:make-application-config)))
    (setf (ntop.shared.application:application-config-memory-legend-position config)
          position)
    config))

(defun %gpu-panel-rows (width height readings &optional gpu-series-p)
  (let ((screen (cl-tty-kit:make-screen width height)))
    (ntop.ui:draw-widget
     :memory screen
     (ntop.ui:make-rectangle :x 0 :y 0 :width width :height height)
     nil
     (ntop.shared.application:make-application-config)
     (append (%f2-memory-fixture-series)
             (list :gpu-readings readings)
             (when gpu-series-p
               (list :gpu-memory-series
                     (list (ntop.ui:make-chart-series
                            :name "GPU" :samples (%f2-memory-history '(1 2 3))))
                     :gpu-memory-total-bytes 4))))
    (loop for row below height
          collect (cl-tty-kit:screen-row-string screen row))))

(cl-weave:describe "GPU title fallback"
  (cl-weave:it "shows usage and memory in the 80x24 title"
    (let ((rows (%gpu-screen-rows 80 24 (list (%gpu-screen-mac-device)))))
      (cl-weave:expect (subseq (first rows) 53 80)
                       :to-equal "┌ Memory ─ GPU 33% 2.7GiB ┐")
      (cl-weave:expect (%gpu-screen-contains-p "GPU:" rows) :to-be nil)))

  (cl-weave:it "shrinks to the usage when the memory does not fit"
    (cl-weave:expect
     (subseq (first (%gpu-screen-rows 80 24 (list (%gpu-screen-mac-device 100))))
             53 80)
     :to-equal "┌ Memory ─ GPU 100% ──────┐"))

  (cl-weave:it "keeps the plain title when nothing fits"
    (cl-weave:expect
     (not (null (search "┌ Memory ───┐"
                        (first (%gpu-screen-rows
                                40 12 (list (%gpu-screen-mac-device)))))))
     :to-be t))

  (cl-weave:it "uses the legend and a plain title at 180x50"
    (let ((rows (%gpu-screen-rows 180 50 (list (%gpu-screen-mac-device)))))
      (cl-weave:expect (%gpu-screen-contains-p "│GPU: 33% use 2.7GiB " rows)
                       :to-be t)
      (cl-weave:expect (%gpu-screen-contains-p "GPU: 33% use 2.7GiB/" rows)
                       :to-be nil)
      (cl-weave:expect (%gpu-screen-contains-p "┌ Memory ───" rows) :to-be t)
      (cl-weave:expect (%gpu-screen-contains-p "AGX" rows) :to-be nil)))

  (cl-weave:it "moves the values to the title when the legend is disabled"
    (let ((rows (%gpu-screen-rows 180 50 (list (%gpu-screen-mac-device))
                                  :config (%gpu-legend-config :none))))
      (cl-weave:expect (%gpu-screen-contains-p "┌ Memory ─ GPU 33% 2.7GiB ─" rows)
                       :to-be t)
      (cl-weave:expect (%gpu-screen-contains-p "RAM:" rows) :to-be nil)))

  (cl-weave:it "keeps the RAM legend unchanged for a 30-column plot"
    (let* ((reading (%gpu-test-reading "GPU" 33 27/10 24))
           (plain (%gpu-panel-rows 35 16 nil))
           (rows (%gpu-panel-rows 35 16 (list reading))))
      (cl-weave:expect (search " Memory ─ GPU 33% 2.7GiB " (first rows)) :to-be 0)
      (cl-weave:expect (rest rows) :to-equal (rest plain))))

  (cl-weave:it "never changes the RAM and SWP legend at any panel size"
    (cl-weave:expect
     (loop for width from 1 to 70
           nconc
           (loop for height from 1 to 20
                 for plain = (%gpu-panel-rows width height nil)
                 for rows = (%gpu-panel-rows
                             width height
                             (list (%gpu-test-reading "GPU0" 33 27/10 24)
                                   (%gpu-test-reading "GPU1" 5 1 8)))
                 for legend-p = (%gpu-screen-contains-p "GPU0:" rows)
                 unless
                 (flet ((same-p (text)
                          (eq (%gpu-screen-contains-p text plain)
                              (%gpu-screen-contains-p text rows))))
                   (and (same-p "RAM: 75%   6.0GiB/8.0GiB")
                        (same-p "SWP: 50%   1.0GiB/2.0GiB")
                        (same-p "RAM")
                        (same-p "SWP")
                        (eq legend-p (%gpu-screen-contains-p "GPU1:" rows))
                        (if legend-p
                            (and (%gpu-screen-contains-p
                                  "GPU0: 33% use 2.7GiB/24.0GiB" rows)
                                 (%gpu-screen-contains-p
                                  "GPU1:  5% use 1.0GiB/8.0GiB" rows)
                                 (string= (first plain) (first rows)))
                            (equal (rest plain) (rest rows)))))
                 collect (list width height)))
     :to-equal nil))

  (cl-weave:it "lists a GPU without a line and numbers GPUs by discovery"
    (let ((rows (%gpu-screen-rows
                 180 50
                 (list (%gpu-screen-device nil nil)
                       (%gpu-screen-device 40 nil)
                       (%gpu-screen-device 7 1 :total-gib 8)))))
      (cl-weave:expect (%gpu-screen-contains-p "GPU0" rows) :to-be nil)
      (cl-weave:expect (%gpu-screen-contains-p "│GPU1: 40% use " rows) :to-be t)
      (cl-weave:expect (%gpu-screen-contains-p "│GPU2:  7% use 1.0GiB/8.0GiB" rows)
                       :to-be t)))

  (cl-weave:it "draws the panel as without a GPU when no value is available"
    (let ((plain (%gpu-screen-rows 180 50 nil))
          (empty (list (%gpu-screen-device nil nil))))
      (cl-weave:expect (%gpu-screen-rows 180 50 empty) :to-equal plain)
      (cl-weave:expect
       (%gpu-screen-rows 180 50 (list (%gpu-screen-mac-device))
                         :final-devices empty)
       :to-equal plain)))

  (cl-weave:it "keeps the GPU line when the values move to the title"
    (cl-weave:expect
     (equal (rest (%gpu-panel-rows 35 16 nil t))
            (rest (%gpu-panel-rows
                   35 16 (list (%gpu-test-reading "GPU" 33 27/10)) t)))
     :to-be t)))

(cl-weave:describe "GPU view titles"
  (cl-weave:it-each
   (("┌ GPU utilization (%) ─") (" GPU memory (%) "))
   "pads the title ~S"
   (title)
   (let ((rows (%gpu-screen-rows 180 50 (list (%gpu-screen-mac-device))
                                 :view :gpu)))
     (cl-weave:expect (%gpu-screen-contains-p title rows) :to-be t)
     (cl-weave:expect (%gpu-screen-contains-p "┌GPU" rows) :to-be nil)))

  (cl-weave:it "draws the utilization graph in the top rows of a 100x20 screen"
    (let ((rows (%gpu-screen-rows 100 20 (list (%gpu-screen-mac-device))
                                  :view :gpu)))
      (cl-weave:expect (search "┌ GPU utilization (%) " (first rows)) :to-be 67)
      (cl-weave:expect (subseq (second rows) 67 73) :to-equal "│100%│")
      (cl-weave:expect
       (not (null (find-if (lambda (character)
                             (< #x2800 (char-code character) #x2900))
                           (second rows) :start 73)))
       :to-be t))))
