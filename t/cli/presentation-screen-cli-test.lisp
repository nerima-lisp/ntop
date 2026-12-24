(in-package #:ntop.test)

(cl-weave:describe
 "CLI fixture screen behavior"
 (cl-weave:it
  "keeps default and expanded Memory fixture screens unchanged by --free_arc"
  (flet ((screen-cells (screen)
                       (loop for y below (cl-tty-kit:screen-height screen)
                             collect
                             (loop for x below (cl-tty-kit:screen-width screen)
                                   for cell = (cl-tty-kit:screen-cell screen x y)
                                   collect
                                   (list (cl-tty-kit:cell-char cell)
                                         (cl-tty-kit:cell-style cell)))))
         (capture-screen (arguments columns rows selected-widget)
                         (let* ((calls 0)
                                (captured-config nil)
                                (captured-screen nil)
                                (ntop.cli::*application-runner*
                                 (lambda (config collectors clock render
                                                 &key on-action on-snapshot history-stores
                                                      on-terminal-change)
                                   (declare (ignore collectors clock render on-action
                                                    on-snapshot history-stores on-terminal-change))
                                   (incf calls)
                                   (setf captured-config config)
                                   (multiple-value-bind
                                       (areas screen)
                                       (%wp12b-screen-render
                                        columns rows
                                        :state
                                        (and selected-widget
                                             (ntop.app.domain:make-app-state
                                              :selected-widget selected-widget
                                              :expanded-p
                                              (ntop.shared.application:application-config-expanded-p
                                               config)))
                                        :config config)
                                     (declare (ignore areas))
                                     (setf captured-screen screen)))))
                           (let ((status
                                  (let ((*standard-output* (make-string-output-stream))
                                        (*error-output* (make-string-output-stream)))
                                    (ntop.cli::%run-cli (cons "ntop" arguments)))))
                             (values status calls captured-config captured-screen)))))
    (dolist (layout '((nil nil) (t :memory)))
      (destructuring-bind (expanded selected-widget) layout
        (dolist (size '((80 24) (160 48)))
          (destructuring-bind (columns rows) size
            (let ((arguments (when expanded '("--expanded"))))
              (multiple-value-bind
                  (base-status base-calls base-config base-screen)
                  (capture-screen arguments columns rows selected-widget)
                (multiple-value-bind
                    (flagged-status flagged-calls flagged-config flagged-screen)
                    (capture-screen
                     (append arguments '("--free_arc"))
                     columns rows selected-widget)
                  (cl-weave:expect base-status :to-equal 0)
                  (cl-weave:expect base-calls :to-equal 1)
                  (cl-weave:expect
                   (ntop.shared.application:application-config-expanded-p base-config)
                   :to-equal expanded)
                  (cl-weave:expect flagged-status :to-equal 0)
                  (cl-weave:expect flagged-calls :to-equal 1)
                  (cl-weave:expect
                   (ntop.shared.application:application-config-expanded-p flagged-config)
                   :to-equal expanded)
                  (cl-weave:expect
                   (not (null (search "Esc to go back"
                                      (cl-tty-kit:screen-row-string base-screen 0))))
                   :to-equal expanded)
                  (cl-weave:expect (screen-cells flagged-screen)
                                   :to-equal
                                   (screen-cells base-screen))))))))))))

(defun %cli-startup-state (&rest arguments)
  (let ((config
          (ntop.cli::%config-from-invocation (cli-test-parse arguments)))
        (state nil))
    (%run-terminal-application-with-loop
     (lambda (startup-state &rest loop-arguments)
       (declare (ignore loop-arguments))
       (setf state startup-state))
     (lambda (&rest render-arguments)
       (declare (ignore render-arguments)))
     :config config)
    (values state config)))

(defun %cli-startup-widgets (state config)
  (loop for (widget . nil) in
        (ntop.app.presentation::%screen-layout-placements
         120 36 state
         (ntop.app.presentation::%screen-layout-mode state config))
        collect (ntop.app.presentation::%screen-layout-widget widget state)))

(defun %cli-screen-styled-text (screen style-role)
  (let ((style (ntop.ui:presentation-theme-style :default style-role)))
    (with-output-to-string (stream)
      (dotimes (y (cl-tty-kit:screen-height screen))
        (dotimes (x (cl-tty-kit:screen-width screen))
          (let ((cell (cl-tty-kit:screen-cell screen x y)))
            (when (equal (cl-tty-kit:cell-style cell) style)
              (write-char (cl-tty-kit:cell-char cell) stream))))))))

(cl-weave:describe
 "CLI default widget startup layout"
 (cl-weave:it
  "places and draws the expanded widget for every accepted default widget type"
  (let ((cases '(("cpu" :cpu) ("mem" :memory)
                 ("net" :network) ("network" :network)
                 ("proc" :process-table) ("process" :process-table)
                 ("processes" :process-table)
                 ("temp" :temperature) ("temperature" :temperature)
                 ("disk" :disk)
                 ("batt" :cpu) ("battery" :cpu))))
    (cl-weave:expect
     (set-exclusive-or
      (mapcar #'first cases)
      (ntop.app.domain:parity-flag-values
       (ntop.cli::%flag-by-name "default_widget_type"))
      :test #'string=)
     :to-equal nil)
    (cl-weave:expect
     (loop for (value nil) in cases
           collect
           (multiple-value-bind (state config)
               (%cli-startup-state "--expanded" "--default-widget-type" value)
             (list value
                   (loop for (widget . nil) in
                         (ntop.app.presentation::%screen-layout-placements
                          80 24 state
                          (ntop.app.presentation::%screen-layout-mode
                           state config))
                         collect
                         (ntop.app.presentation::%screen-layout-widget
                          widget state))
                   (multiple-value-bind (areas screen text)
                       (%wp12b-screen-render 80 24 :state state :config config)
                     (declare (ignore areas screen))
                     (not (null (find-if #'graphic-char-p
                                         (remove #\Space text))))))))
     :to-equal
     (loop for (value widget) in cases
           collect (list value (list widget) t)))))
 (cl-weave:it-each
  (("batt") ("battery"))
  "selects the battery view for ~A when --battery is set"
  (value)
  (multiple-value-bind (state config)
      (%cli-startup-state "--battery" "--default-widget-type" value)
    (let ((widgets (%cli-startup-widgets state config)))
      (cl-weave:expect (not (null (member :battery widgets))) :to-be t)
      (cl-weave:expect (member :temperature widgets) :to-equal nil))
    (let ((next-state
            (ntop.app.application::transition-application-state
             state
             (ntop.app.domain:make-app-action :kind :toggle-widget-v))))
      (cl-weave:expect
       (not (null (member :temperature
                          (%cli-startup-widgets next-state config))))
       :to-be t)))
  (multiple-value-bind (state config)
      (%cli-startup-state "--battery" "--expanded"
                          "--default-widget-type" value)
    (cl-weave:expect (%cli-startup-widgets state config)
                     :to-equal (list :battery))))
 (cl-weave:it-each
  (("batt") ("battery"))
  "selects the CPU widget for ~A without --battery"
  (value)
  (multiple-value-bind (state config)
      (%cli-startup-state "--default-widget-type" value)
    (cl-weave:expect (ntop.app.domain:app-state-selected-widget state)
                     :to-be :cpu)
    (cl-weave:expect
     (not (null (member :temperature (%cli-startup-widgets state config))))
     :to-be t)))
 (cl-weave:it-each
  (("disk" :disk "◄ Temperature" "Processes ►")
   ("temp" :temperature "◄ Processes" "Disks ►")
   ("temperature" :temperature "◄ Processes" "Disks ►")
   ("proc" :process-table "◄ Disks" "Temperature ►")
   ("cpu" :process-table "◄ Disks" "Temperature ►")
   ("batt" :process-table "◄ Disks" "Temperature ►")
   ("disk" :disk "◄ Battery" "Processes ►" "--battery")
   ("temp" :temperature "◄ Processes" "Battery ►" "--battery")
   ("proc" :process-table "◄ Disks" "Temperature ►" "--battery")
   ("batt" :process-table "◄ Disks" "Temperature ►" "--battery"))
  "opens the basic table for ~A"
  (value widget left right &rest extra)
  (progn
    (multiple-value-bind (state config)
        (apply (function %cli-startup-state)
               "--basic" "--default-widget-type" value extra)
      (cl-weave:expect
       (first (last (%cli-startup-widgets state config)))
       :to-be widget)
      (multiple-value-bind (areas screen text)
          (%wp12b-screen-render 120 36 :state state :config config)
        (declare (ignore areas screen))
        (cl-weave:expect (not (null (search left text))) :to-be t)
        (cl-weave:expect (not (null (search right text))) :to-be t))))))

(cl-weave:describe
 "CLI default CPU entry startup selection"
 (cl-weave:it-each
  ((("--default-cpu-entry" "avg") "AVG")
   (("--default-cpu-entry" "average") "AVG")
   (("--default-cpu-entry" "all") "All")
   (() "All")
   (("--default-cpu-entry" "avg" "--hide-avg-cpu") "All"))
  "highlights the CPU legend row for ~S"
  (arguments label)
  (multiple-value-bind (state config)
      (apply (function %cli-startup-state)
             "--expanded" "--default-widget-type" "cpu" arguments)
    (multiple-value-bind (areas screen)
        (%wp12b-screen-render 120 36 :state state :config config)
      (declare (ignore areas))
      (cl-weave:expect
       (string-trim " " (subseq (%cli-screen-styled-text screen :selected-text)
                                0 4))
       :to-equal label)))))
