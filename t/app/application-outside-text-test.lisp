(in-package #:ntop.test)

(defun %code-string (&rest codes)
  (map 'string #'code-char codes))

(defun %name-table-frame (name)
  "Return a drawer of a table 30 columns wide whose only row is called NAME."
  (lambda (screen)
    (ntop.ui:draw-table
     screen
     (ntop.ui:make-rectangle :x 0 :y 0 :width 30 :height 3)
     (ntop.ui:make-table-state)
     (ntop.ui:make-table-config
      :columns (list (ntop.ui:make-table-column
                      :id :name :header "Name" :width-kind :hard :width 30)))
     (list (list :name name)))))

(defun %search-field-frame (query)
  "Return a drawer of the process search field that holds QUERY."
  (lambda (screen)
    (let* ((config (ntop.shared.application:make-application-config :theme :default))
           (state (ntop.process.presentation::make-process-search-field-state
                   :config config)))
      (ntop.process.presentation::transition-process-search-field
       state :insert-text query)
      (ntop.ui:draw-widget
       :process-search screen
       (ntop.ui:make-rectangle :x 0 :y 0 :width 40 :height 5) state config nil))))

(defun %graph-legend-frame (widget name)
  "Return a drawer of the WIDGET graph with a series called NAME."
  (lambda (screen)
    (ntop.ui:draw-widget
     widget screen
     (ntop.ui:make-rectangle :x 0 :y 0 :width 80 :height 20)
     nil
     (ntop.shared.application:make-application-config :theme :default)
     (ecase widget
       (:temperature-graph (list (%f6-temperature-graph-history name '(20.0 30.0))))
       (:disk-io-graph
        (list :read (list (%f5-disk-graph-history name '(0 512)))
              :write (list (%f5-disk-graph-history name '(0 512)))))))))

(defun %last-frame-shows-p (text columns rows &rest frames)
  "Return true when the terminal output of the last of FRAMES has TEXT in it."
  (let ((outputs (%composition-test-frames
                  frames (mapcar (constantly (list columns rows)) frames))))
    (and (search text (%printed-text (first (last outputs)))) t)))

(cl-weave:describe "Outside text on the terminal"
  (cl-weave:it "shows a private-use character in the search field as itself"
    (let ((text (%code-string #x100000 #x100001 #x7A)))
      (cl-weave:expect
       (%last-frame-shows-p text 40 5
                            (%name-table-frame (%code-string #x71 #x302 #x6B #x302))
                            (%search-field-frame text))
       :to-be t)))
  (cl-weave:it-each
      (((#x304B #x3099 #x304D #x3099 #x61 #x62) (#x304C #x304E #x61 #x62))
       ((#x3055 #x309A #x7A) (#x3055 #x309A #x7A))
       ((#x71 #x302 #x7A) (#x71 #x302 #x7A)))
      "keeps the marks of ~S in the search field"
      (codes shown)
    (cl-weave:expect
     (%last-frame-shows-p (apply #'%code-string shown) 40 5
                          (%search-field-frame (apply #'%code-string codes)))
     :to-be t))
  (cl-weave:it-each ((:temperature-graph) (:disk-io-graph))
      "keeps outside characters in the legend of ~S"
      (widget)
    (let ((name (%code-string #x71 #x302 #x100000 #x7A)))
      (cl-weave:expect
       (%last-frame-shows-p name 80 20
                            (%name-table-frame (%code-string #x6B #x302))
                            (%graph-legend-frame widget name))
       :to-be t)))
  (cl-weave:it "shows later names whole after a name with more clusters than exist"
    (let ((hostile (with-output-to-string (output)
                     (loop for mark in '(#x302 #x303 #x30D #x310)
                           do (loop for base from #x4E00 below #x9000
                                    do (write-char (code-char base) output)
                                       (write-char (code-char mark) output)))))
          (later (%code-string #x100005 #x6A #x323 #x7A)))
      (cl-weave:expect
       (%last-frame-shows-p later 40 5
                            (%name-table-frame hostile) (%name-table-frame later))
       :to-be t))))
