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
                                                 &key on-action on-snapshot history-stores)
                                   (declare (ignore collectors clock render on-action
                                                    on-snapshot history-stores))
                                   (incf calls)
                                   (setf captured-config config)
                                   (multiple-value-bind
                                       (areas screen)
                                       (%wp12b-screen-render
                                        columns rows
                                        :state
                                        (and selected-widget
                                             (ntop.app.domain:make-app-state
                                              :selected-widget selected-widget))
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
                  (cl-weave:expect (screen-cells flagged-screen)
                                   :to-equal
                                   (screen-cells base-screen))))))))))))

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
                 ("batt" :battery) ("battery" :battery))))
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
           (let* ((config
                   (ntop.cli::%config-from-invocation
                    (cli-test-parse
                     (list "--expanded" "--default-widget-type" value))))
                  (state nil))
             (%run-terminal-application-with-loop
              (lambda (startup-state &rest arguments)
                (declare (ignore arguments))
                (setf state startup-state))
              (lambda (&rest arguments)
                (declare (ignore arguments)))
              :config config)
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
           collect (list value (list widget) t))))))
