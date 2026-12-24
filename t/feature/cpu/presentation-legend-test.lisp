(in-package #:ntop.test)

(cl-weave:describe "CPU basic empty width"
  (cl-weave:it "does not draw an empty value into a zero-width area"
    (let* ((screen (cl-tty-kit:make-screen 8 1))
           (config (ntop.shared.application:make-application-config :basic-p t)))
      (ntop.ui:draw-widget
       :cpu screen
       (ntop.ui:make-rectangle :x 0 :y 0 :width 0 :height 1)
       nil config nil)
      (cl-weave:expect
       (search "N/A" (cl-tty-kit:screen-to-string screen))
       :to-equal nil))))

(cl-weave:describe "CPU legend without layout"
  (cl-weave:it "keeps a one-character row label when no column fits"
    (let* ((sample (getf (%f1-cpu-fixture-series) :sample))
           (config
             (ntop.shared.application:make-application-config :expanded-p t)))
      (multiple-value-bind (columns rows)
          (ntop.cpu.presentation::%cpu-legend-view sample config 0)
        (cl-weave:expect columns :to-equal nil)
        (cl-weave:expect (getf (first rows) :label) :to-equal "All")
        (cl-weave:expect (getf (third rows) :label) :to-equal "0"))
      (let* ((screen (cl-tty-kit:make-screen 8 1))
             (rectangle (ntop.ui:make-rectangle :x 0 :y 0 :width 0 :height 1)))
        (ntop.cpu.presentation::%draw-cpu-legend
         screen rectangle (ntop.ui:make-table-state) sample config "default")
        (cl-weave:expect
         (search "All" (cl-tty-kit:screen-to-string screen))
         :to-equal nil)))))

(cl-weave:describe "CPU legend text and frame layout"
  (cl-weave:it "uses theme text for missing row styles and unknown roles"
    (let* ((screen (cl-tty-kit:make-screen 16 2))
           (target
             (ntop.cpu.presentation::%make-cpu-legend-target
              screen "default" nil 0 0)))
      (ntop.ui:draw-table-text target 0 0 "fallback" :unknown)
      (ntop.ui:draw-table-text target 0 1 "normal" :normal)
      (cl-weave:expect
       (search "fallback" (cl-tty-kit:screen-to-string screen))
       :to-be 0)
      (cl-weave:expect
       (search "normal" (cl-tty-kit:screen-to-string screen))
       :to-be 17)))
  ;; bottom 0.14.9 src/canvas/components/data_table/draw.rs:162-165,201-222,258-262;
  ;; src/options/config/flags.rs:15-22; src/constants.rs:8-10.
  (cl-weave:it "aligns framed CPU header, rows, and click targets with BTM"
    (let* ((sample (getf (%f1-cpu-fixture-series) :sample))
           (config (ntop.shared.application:make-application-config))
           (screen (cl-tty-kit:make-screen 7 7))
           (rectangle (ntop.ui:make-rectangle :x 0 :y 0 :width 7 :height 6))
           (areas
             (let ((ntop.cpu.presentation::*cpu-legend-external-frame-p* t))
               (ntop.cpu.presentation::%draw-cpu-legend
                screen rectangle (ntop.ui:make-table-state) sample config "default"))))
      (cl-weave:expect
       (subseq (cl-tty-kit:screen-row-string screen 1) 1 6)
       :to-equal "CPU  ")
      (cl-weave:expect
       (subseq (cl-tty-kit:screen-row-string screen 2) 1 6)
       :to-equal "All ▲")
      (cl-weave:expect
       (ntop.ui:clickable-area-action (first areas))
       :to-be
       :select-row)
      (cl-weave:expect
       (ntop.ui:rectangle-y
        (ntop.ui:clickable-area-rectangle (first areas)))
       :to-be
       2)))
  ;; BTM 0.15.0: src/canvas/components/data_table/draw.rs, DataTable::draw.
  (cl-weave:it "draws only a message in the list before the first sample"
    (let* ((config (ntop.shared.application:make-application-config))
           (screen (cl-tty-kit:make-screen 64 16))
           (rectangle (ntop.ui:make-rectangle :x 0 :y 0 :width 64 :height 16))
           (state (ntop.ui:make-table-state :selected-index 1))
           (areas
             (let ((ntop.cpu.presentation::*cpu-legend-external-frame-p* t))
               (ntop.cpu.presentation::%draw-cpu-legend
                screen rectangle state nil config "default"))))
      (ntop.app.presentation::%screen-draw-frame screen rectangle config nil)
      (let ((output (cl-tty-kit:screen-to-string screen)))
        (cl-weave:expect
         (cl-tty-kit:cell-char (cl-tty-kit:screen-cell screen 0 0))
         :to-be
         (char "┌" 0))
        (cl-weave:expect
         (loop for text in '("CPU" "Use" "All" "AVG") collect (search text output))
         :to-equal '(nil nil nil nil))
        (cl-weave:expect
         (string-trim "│ " (cl-tty-kit:screen-row-string screen 1))
         :to-equal "No data")
        (cl-weave:expect
         (cl-tty-kit:cell-style (cl-tty-kit:screen-cell screen 1 1))
         :to-equal (ntop.ui:presentation-theme-style "default" :text))
        (cl-weave:expect (ntop.ui:table-state-selected-index state) :to-be 1)
        (cl-weave:expect
         (getf (second (ntop.cpu.presentation::%cpu-legend-rows nil config 7))
               :usage)
         :to-equal
         "No data")
        (cl-weave:expect areas :to-equal nil))
      (let ((sample (ntop.cpu.domain:make-cpu-sample :sampled-at 1d0)))
        (cl-weave:expect
         (getf (second (ntop.cpu.presentation::%cpu-legend-rows sample config 7))
               :usage)
         :to-equal
         "N/A")
        (cl-weave:expect (ntop.cpu.presentation::%cpu-title nil)
                         :to-equal
                         " CPU ─ No data ")
        (cl-weave:expect (ntop.cpu.presentation::%cpu-title sample)
                         :to-equal
                         " CPU ─ N/A N/A N/A ")))
      (let* ((empty-screen (cl-tty-kit:make-screen 16 1))
             (empty-rectangle
               (ntop.ui:make-rectangle :x 0 :y 0 :width 16 :height 1)))
        (ntop.cpu.presentation::%draw-cpu-empty empty-screen empty-rectangle "default")
        (cl-weave:expect
         (not (null (search "No data" (cl-tty-kit:screen-to-string empty-screen))))
         :to-be
         t)))
  (cl-weave:it-each ((1 "N") (5 "No da") (6 "No dat") (7 "No data"))
      "cuts the empty CPU text to ~A columns"
      (width expected)
    (let ((screen (cl-tty-kit:make-screen width 1)))
      (ntop.cpu.presentation::%draw-cpu-empty
       screen (ntop.ui:make-rectangle :x 0 :y 0 :width width :height 1)
       "default")
      (cl-weave:expect
       (cl-tty-kit:screen-row-string screen 0) :to-equal expected))))

(cl-weave:describe "CPU list usage rounding"
  (cl-weave:it-each
   ((0.5d0 "0%" "  1%") (2.5d0 "2%" "  3%") (12.5d0 "12%" " 13%")
    (13.5d0 "14%" " 14%") (100 "100%" "100%"))
   "rounds ~A half to even in the list and half up in basic mode"
   (usage list-text basic-text)
   (cl-weave:expect
    (list (ntop.cpu.presentation::%cpu-usage-text usage)
          (ntop.ui:format-cpu-basic-percent usage nil))
    :to-equal (list list-text basic-text))))
