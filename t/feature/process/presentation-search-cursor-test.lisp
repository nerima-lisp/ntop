(in-package #:ntop.test)

(defun %search-field-after (query actions)
  (let ((state (ntop.process.presentation:make-process-search-field-state)))
    (ntop.process.presentation:transition-process-search-field
     state :insert-text query)
    (loop for (action count) in actions
          do (dotimes (step (or count 1))
               (ntop.process.presentation:transition-process-search-field
                state action)))
    state))

(defun %search-field-query-and-cursor (state)
  (list (ntop.process.application:process-search-state-query
         (ntop.process.presentation:process-search-field-state-application-state
          state))
        (ntop.process.presentation::process-search-field-state-cursor-index
         state)))

(defun %search-field-row (state &optional (width 14))
  "Draw STATE in a field with WIDTH - 4 columns for the query."
  (let ((screen (cl-tty-kit:make-screen width 5))
        (config (ntop.shared.application:make-application-config
                 :theme :default)))
    (ntop.ui:draw-widget
     :process-search screen
     (ntop.ui:make-rectangle :x 0 :y 0 :width width :height 5)
     state config nil)
    (list (string-right-trim
           " " (coerce (loop for x from 3 below (1- width)
                             collect (cl-tty-kit:cell-char
                                      (cl-tty-kit:screen-cell screen x 1)))
                       'string))
          (loop for x from 3 below (1- width)
                when (equal (cl-tty-kit:cell-style
                             (cl-tty-kit:screen-cell screen x 1))
                            (ntop.ui:presentation-theme-style
                             :default :selected-text))
                  collect (- x 3)))))

(cl-weave:describe "Process search cursor on grapheme clusters"
  (cl-weave:it-each
      (("a👍🏽b" ((:move-left 2)) ("a👍🏽b" 1))
       ("a👍🏽b" ((:move-left 2) (:delete-forward)) ("ab" 1))
       ("a👍🏽b" ((:move-left) (:backspace)) ("ab" 1))
       ("a👍🏽b" ((:move-home) (:move-right 2)) ("a👍🏽b" 3))
       ("🇨🇦x" ((:move-home) (:delete-forward)) ("x" 0))
       ("ab　cd" ((:delete-previous-word)) ("ab　" 3))
       ("ab　" ((:delete-previous-word)) ("" 0))
       ("ab　cd" ((:move-word-left)) ("ab　cd" 3))
       ("ab　cd" ((:move-home) (:move-word-right)) ("ab　cd" 3))
       ("abc" ((:move-home) (:backspace) (:move-left)) ("abc" 0))
       ("abc" ((:delete-forward) (:move-right)) ("abc" 3)))
      "edits ~S with ~S into ~S"
      (query actions expected)
    (cl-weave:expect
     (%search-field-query-and-cursor (%search-field-after query actions))
     :to-equal expected))
  (cl-weave:it "puts the cursor after a cluster that typing has joined"
    (let ((state (%search-field-after "🏽" '((:move-home)))))
      (ntop.process.presentation:transition-process-search-field
       state :insert-text "👍")
      (cl-weave:expect (%search-field-query-and-cursor state)
                       :to-equal '("👍🏽" 2))))
  (cl-weave:it "gives each cluster the columns of one glyph"
    (destructuring-bind (text cursor)
        (%search-field-row (%search-field-after "a👍🏽b" '((:move-left))))
      (cl-weave:expect (list (char text 0) (char text 1) (char text 3) cursor)
                       :to-equal '(#\a #\👍 #\b (3))))))

(cl-weave:describe "Process search view of a long query"
  (cl-weave:it-each
      ((() ("hijklmnop" (9)))
       (((:move-left 3)) ("hijklmnop" (6)))
       (((:move-left 9)) ("hijklmnop" (0)))
       (((:move-left 10)) ("ghijklmnop" (0)))
       (((:move-left 12) (:move-right 5)) ("efghijklmn" (5)))
       (((:move-left 12) (:move-end)) ("hijklmnop" (9)))
       (((:move-home)) ("abcdefghij" (0)))
       (((:backspace 2)) ("hijklmn" (7)))
       (((:clear)) ("" (0))))
      "draws abcdefghijklmnop after ~S as ~S"
      (actions expected)
    (let ((state (%search-field-after "abcdefghijklmnop" '())))
      (%search-field-row state)
      (loop for (action count) in actions
            do (dotimes (step (or count 1))
                 (ntop.process.presentation:transition-process-search-field
                  state action)
                 (%search-field-row state)))
      (cl-weave:expect (%search-field-row state) :to-equal expected)))
  (cl-weave:it "keeps the cursor visible after deleting back to the first column"
    (let ((state (%search-field-after
                  (make-string 40 :initial-element #\a) '())))
      (%search-field-row state)
      (loop repeat 9
            do (ntop.process.presentation:transition-process-search-field
                state :backspace)
               (%search-field-row state))
      (cl-weave:expect (%search-field-row state)
                       :to-equal '("aaaaaaaaa" (9)))))
  (cl-weave:it "keeps the cursor visible when the field changes its width"
    (let ((state (%search-field-after "abcdefghijklmnop" '())))
      (%search-field-row state 24)
      (cl-weave:expect (%search-field-row state)
                       :to-equal '("hijklmnop" (9)))
      (cl-weave:expect (%search-field-row state 24)
                       :to-equal '("abcdefghijklmnop" (16)))))
  (cl-weave:it "draws the query from its start without focus"
    (let ((state (%search-field-after "abcdefghijklmnop" '((:blur)))))
      (cl-weave:expect (%search-field-row state)
                       :to-equal '("abcdefghij" ())))))

(cl-weave:describe "Process search with a very long query"
  (cl-weave:it-each
      ((90000 nil)
       (90001 "Compiled regex exceeds size limit of 10485760 bytes.")
       (5000000 "Compiled regex exceeds size limit of 10485760 bytes."))
      "edits and draws ~D characters with the message ~S"
      (size message)
    (let* ((state (%search-field-after
                   (make-string size :initial-element #\d) '()))
           (application-state
             (ntop.process.presentation:process-search-field-state-application-state
              state))
           (syntax-error
             (ntop.process.application:process-search-state-syntax-error
              application-state)))
      (cl-weave:expect
       (and syntax-error
            (ntop.process.domain:process-search-syntax-error-message
             syntax-error))
       :to-equal message)
      (cl-weave:expect
       (null (ntop.process.application:process-search-state-predicate
              application-state))
       :to-be (and message t))
      (cl-weave:expect (first (%search-field-row state)) :to-equal "ddddddddd")
      (ntop.process.presentation:transition-process-search-field
       state :move-left)
      (cl-weave:expect (second (%search-field-query-and-cursor state))
                       :to-be (1- size)))))
