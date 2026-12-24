(in-package #:ntop.test)

(defun %keymap-action-values (inputs context &optional (times '(0d0)))
  "Return (KIND VALUE) for each action INPUTS cause at the matching TIMES."
  (let ((state (ntop.app.application:make-application-keymap-state)))
    (loop for input in inputs
          for now = (or (pop times) 0d0)
          append (mapcar (lambda (action)
                           (list (ntop.app.domain:app-action-kind action)
                                 (ntop.app.domain:app-action-value action)))
                         (nth-value 1 (keymap-test-dispatch-once
                                       state input context now))))))

(defun %character-input (character &rest modifiers)
  "Return the meaning of the key event for CHARACTER with MODIFIERS."
  (let ((result nil))
    (ntop.ui:translate-input
     (cl-tty-kit:make-key-event :type :character :code character
                                :modifiers modifiers)
     nil
     (lambda (meaning) (setf result meaning))
     (lambda (event) (error "Untranslated event ~S." event)))
    result))

(cl-weave:describe "search field keys"
  (cl-weave:it-each ((:process-search) (:help-search))
      "ignores unassigned Alt and Control characters in ~S"
      (dialog)
    (let ((context (ntop.app.domain::make-input-context
                    :active-dialog dialog :search-mode-p t)))
      (cl-weave:expect
       (%keymap-action-values (list (%character-input #\x :alt)
                                    (%character-input #\H :alt)
                                    (%character-input #\y :control))
                              context)
       :to-equal nil)
      (cl-weave:expect
       (%keymap-action-values (list (%character-input #\x)
                                    (%character-input #\H :shift))
                              context)
       :to-equal '((:search "x") (:search "H")))))

  (cl-weave:it "ignores a paste in the help search"
    (cl-weave:expect
     (%keymap-action-values
      (list (ntop.ui::make-input-meaning :kind :paste :text "cpu"))
      (ntop.app.domain::make-input-context
       :active-dialog :help-search :search-mode-p t))
     :to-equal nil)))

(cl-weave:describe "graph and prefix keys"
  (cl-weave:it "completes a prefix whose keys arrive at the same time"
    (cl-weave:expect
     (length (%keymap-action-values
              (list (%character-input #\g) (%character-input #\g))
              (ntop.app.domain::make-input-context :selected-widget :process)
              '(5d0 5d0)))
     :to-be 1))

  (cl-weave:it "zooms the CPU graph only while the graph has the focus"
    (let ((inputs (mapcar #'%character-input '(#\+ #\- #\=))))
      (cl-weave:expect
       (%keymap-action-values inputs (ntop.app.domain::make-input-context
                                      :selected-widget :cpu))
       :to-equal '((:zoom :in) (:zoom :out) (:zoom :reset)))
      (cl-weave:expect
       (%keymap-action-values inputs (ntop.app.domain::make-input-context
                                      :selected-widget :cpu-legend))
       :to-equal nil))))
