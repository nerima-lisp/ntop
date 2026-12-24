(in-package #:ntop.test)

(defun %panel-session-focus (session)
  "Return the part of the screen that takes the keys."
  (let ((state (%table-session-state session))
        (config (%table-session-config session)))
    (or (ntop.app.domain:app-state-active-dialog state)
        (if (ntop.app.domain:app-state-basic-mode-p state)
            (ntop.app.application::focused-table state config)
            (second (%table-session-focus-id session))))))

(defun %panel-session-trail (session keys)
  (loop for key in keys
        do (%table-session-press session key)
        collect (%panel-session-focus session)))

(defun %session-click-area (session action value)
  (let ((rectangle
          (ntop.ui:clickable-area-rectangle
           (find-if (lambda (area)
                      (and (eq (ntop.ui:clickable-area-action area) action)
                           (eql (ntop.ui:clickable-area-value area) value)))
                    (%table-session-areas session)))))
    (%table-session-mouse session "left-button-down"
                          (ntop.ui:rectangle-x rectangle)
                          (ntop.ui:rectangle-y rectangle))))

(cl-weave:describe "Keys that move the focus around Processes"
  (cl-weave:it-each
      ((("/") ("Ctrl+Left" "Ctrl+Right" "Ctrl+Down" "Ctrl+Up" "Ctrl+Down")
        (:process-search :process-search :process-search :process
         :process-search))
       (("s") ("Ctrl+Left" "Ctrl+Down" "Ctrl+Right" "Ctrl+Left")
        (:process-sort :process-sort :process :process-sort))
       (("s") ("Ctrl+Up" "Ctrl+Down" "Ctrl+Right" "Ctrl+Up" "Ctrl+Down")
        (:network :process-sort :process :disks :process))
       (("s" "/") ("Ctrl+Up" "Ctrl+Left" "Ctrl+Down")
        (:process :process-sort :process-search))
       (("/") ("Shift+Up" "Shift+Down") (:process :process-search))
       (("s") ("L" "H" "D" "A" "K" "J" "W" "S")
        (:process :process-sort :process :process-sort
         :network :process-sort :network :process-sort))
       (("e" "s" "/") ("Ctrl+Up" "Ctrl+Up" "Ctrl+Left" "Ctrl+Up" "Ctrl+Down")
        (:process :process :process-sort :process-sort :process-search)))
      "after ~S, ~S focuses ~S"
      (opening keys expected)
    (cl-weave:expect (%panel-session-trail (%open-panel-session opening) keys)
                     :to-equal expected))
  (cl-weave:it-each
      ((("s") ("Ctrl+Right" "Ctrl+Left" "Ctrl+Left" "Ctrl+Right" "Ctrl+Right"
               "Ctrl+Right" "Ctrl+Left")
        (:process :process-sort :disk :process-sort :process :temperature
         :process))
       (("/") ("Ctrl+Up" "Ctrl+Down" "Ctrl+Left" "Ctrl+Right" "Ctrl+Down"
               "Ctrl+Right" "Ctrl+Left")
        (:process :process-search :disk :process :process-search :temperature
         :process))
       (("s" "/") ("Ctrl+Up" "Ctrl+Left" "Ctrl+Down" "Ctrl+Down")
        (:process :process-sort :process-search :process-search)))
      "in basic mode after ~S, ~S focuses ~S"
      (opening keys expected)
    (cl-weave:expect
     (%panel-session-trail (%open-panel-session opening :basic-p t) keys)
     :to-equal expected))
  (cl-weave:it "types capital letters and moves the cursor in the search box"
    (let ((session (%open-panel-session '("/" "K" "J" "Ctrl+Up" "Ctrl+Down"
                                          "Left" "H"))))
      (cl-weave:expect (%panel-session-query session) :to-equal "KHJ")
      (cl-weave:expect (%panel-session-focus session) :to-be :process-search)))
  (cl-weave:it-each
      (("Enter") ("Escape"))
      "focuses the table when ~A closes a search opened from the sort list"
      (key)
    (let ((session (%open-panel-session (list "s" "/" key "j"))))
      (cl-weave:expect (%panel-session-focus session) :to-be :process)
      (cl-weave:expect (%panel-session-search-open-p session) :to-be nil)
      (cl-weave:expect (%panel-session-list-open-p session) :to-be t)
      (cl-weave:expect (%table-session-index session :process) :to-equal 1))))

(cl-weave:describe "Clickable buttons"
  (cl-weave:it-each
      ((-1 (:disk :temperature :process)) (1 (:temperature :disk :process)))
      "steps through the basic tables with the arrow ~A"
      (offset expected)
    (let ((session (%open-table-session :process :basic-p t)))
      (cl-weave:expect
       (loop repeat 3
             do (%session-click-area session :basic-table-arrow offset)
             collect (%panel-session-focus session))
       :to-equal expected)))
  (cl-weave:it-each
      (("/") ("s"))
      "leaves the panel opened by ~A and returns to the table"
      (key)
    (let ((session (%open-panel-session (list key) :basic-p t)))
      (%session-click-area session :basic-table-arrow -1)
      (cl-weave:expect (%panel-session-focus session) :to-be :disk)
      (%session-click-area session :basic-table-arrow 1)
      (cl-weave:expect (%panel-session-focus session) :to-be :process)))
  (cl-weave:it "makes only the arrow text clickable"
    (let* ((session (%open-table-session :process :basic-p t))
           (areas (remove :basic-table-arrow (%table-session-areas session)
                          :key #'ntop.ui:clickable-area-action
                          :test-not #'eq)))
      (cl-weave:expect
       (loop for area in areas
             for rectangle = (ntop.ui:clickable-area-rectangle area)
             for x = (ntop.ui:rectangle-x rectangle)
             collect (subseq (cl-tty-kit:screen-row-string
                              (%table-session-screen session)
                              (ntop.ui:rectangle-y rectangle))
                             x (+ x (ntop.ui:rectangle-width rectangle))))
       :to-equal '("◄ Disks" "Temperature ►"))))
  (cl-weave:it-each
      ((nil) (t))
      "selects the first and last visible kill choices when clicked, simple dialog ~A"
      (simple-p)
    (let* ((config (ntop.shared.application:make-application-config
                    :disable-advanced-kill-p simple-p))
           (session (%open-table-session :process :config config)))
      (%table-session-press session "Delete")
      (flet ((choices ()
               (loop for area in (%table-session-areas session)
                     when (eq (ntop.ui:clickable-area-action area) :kill-choice)
                       collect (ntop.ui:clickable-area-value area)))
             (selected ()
               (ntop.ui:table-state-selected-index
                (ntop.process.presentation::process-termination-dialog-state-selection-state
                 (gethash :process-kill (%table-session-states session))))))
        (cl-weave:expect (< 1 (length (choices))) :to-be t)
        (dolist (pick (list #'first (lambda (values) (first (last values)))))
          (let ((choice (funcall pick (choices))))
            (%session-click-area session :kill-choice choice)
            (cl-weave:expect (selected) :to-equal choice)))
        (cl-weave:expect (%panel-session-focus session)
                         :to-be :process-kill)))))
