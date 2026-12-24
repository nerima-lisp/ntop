(in-package #:ntop.test)

(defun %terminal-output-screen (text)
  (let ((screen (cl-tty-kit:make-screen 12 1)))
    (cl-tty-kit:screen-write-string screen 0 0 text)
    screen))

(defun %terminal-output (text previous-text)
  (let ((diff (with-output-to-string (output)
                (cl-tty-kit:render-diff
                 (%terminal-output-screen text)
                 (and previous-text (%terminal-output-screen previous-text))
                 output))))
    (with-output-to-string (output)
      (ntop.app.application::%write-terminal-diff diff output))))

(cl-weave:describe "terminal output"
  (cl-weave:it-each
      (("日c" nil "日c") ("日本語 c" nil "日本語 c") ("a日 b" nil "a日 b")
       ("日c" "xyz" "日c") ("日本c" "日xyz" "本c"))
      "writes nothing for the right half of a wide character"
      (text previous expected)
    (cl-weave:expect (and (search expected (%terminal-output text previous)) t)
                     :to-be t))
  (cl-weave:it-each
      ((#x301 "e" nil) (#x3099 "カ" nil) (#xFE0F "e" nil) (#x200D "e" nil)
       (#x301 "e" "xyz") (#x3099 "カ" "xyz"))
      "writes a blank for the cell of a zero-width character"
      (code base previous)
    (let ((output (%terminal-output (format nil "~A~Cc" base (code-char code))
                                    previous)))
      (cl-weave:expect (find (code-char code) output) :to-be nil)
      (cl-weave:expect (and (search (format nil "~A c" base) output) t)
                       :to-be t)))
  (cl-weave:it "adds a carriage return only where one is missing"
    (cl-weave:expect
     (with-output-to-string (output)
       (ntop.app.application::%write-terminal-diff
        (format nil "a~%b~C~%" #\Return) output))
     :to-equal
     (format nil "a~C~%b~C~%" #\Return #\Return))))

(defun %composition-test-frames (draw-frames sizes)
  "Render one frame per DRAW-FRAMES entry at the matching (COLUMNS ROWS) in SIZES.
Return the terminal output of each frame and the final composed screen."
  (let* ((config (ntop.shared.application:make-application-config))
         (state (ntop.app.domain:make-app-state :selected-widget :cpu))
         (draw-frame nil)
         (composition
          (ntop.app.application:make-application-composition
           config :draw-screen
           (lambda (target state config snapshot columns rows reasons series)
             (declare (ignore state config snapshot columns rows reasons series))
             (funcall draw-frame target)
             nil))))
    (values
     (loop for draw in draw-frames
           for (columns rows) in sizes
           do (setf draw-frame draw)
           collect (with-output-to-string (stream)
                     (let ((*standard-output* stream))
                       (funcall
                        (ntop.app.application:application-composition-render
                         composition)
                        state config nil columns rows nil))))
     (ntop.app.application::application-composition-screen composition))))
(defun %draw-dense-composition-frame (character color)
  (lambda (screen)
    (dotimes (y (cl-tty-kit:screen-height screen))
      (loop for x from (mod y 2) below (cl-tty-kit:screen-width screen) by 2
            do (cl-tty-kit:screen-put-cell
                screen x y character :style (list (list :fg color)))))))
(defun %terminal-row-widths (output)
  "Return how many columns each line of OUTPUT advances, ignoring CSI sequences."
  (let ((widths (list 0))
        (csi-p nil))
    (loop for character across output
          do (cond
               (csi-p (when (alpha-char-p character) (setf csi-p nil)))
               ((char= character #\Escape) (setf csi-p t))
               ((char= character #\Newline) (push 0 widths))
               (t (incf (first widths) (cl-tty-kit:char-width character)))))
    (nreverse widths)))

(cl-weave:describe "terminal clearing"
  (cl-weave:it "repaints a dense update without clearing the terminal"
    (multiple-value-bind (outputs screen)
        (%composition-test-frames
         (list (%draw-dense-composition-frame #\a 1)
               (%draw-dense-composition-frame #\b 2))
         '((40 10) (40 10)))
      (let ((clear (cl-tty-kit:ansi-clear-screen))
            (repaint (cl-tty-kit:render-screen screen)))
        (cl-weave:expect (search clear (first outputs)) :to-be 0)
        (cl-weave:expect (search clear repaint) :to-be 0)
        (cl-weave:expect (search clear repaint :start2 1) :to-be nil)
        (cl-weave:expect (second outputs)
                         :to-equal (subseq repaint (length clear))))))
  (cl-weave:it "covers every column of the previous frame under zero-width characters"
    (let ((outputs
           (%composition-test-frames
            (list (%draw-dense-composition-frame #\a 1)
                  (lambda (screen)
                    (funcall (%draw-dense-composition-frame #\b 2) screen)
                    (cl-tty-kit:screen-write-string
                     screen 0 3 (format nil "e~C" (code-char #x301)))
                    (cl-tty-kit:screen-write-string
                     screen 0 5 (format nil "カ~C~C" (code-char #x3099)
                                        (code-char #xFE0F)))))
            '((40 10) (40 10)))))
      (cl-weave:expect
       (search (cl-tty-kit:ansi-clear-screen) (second outputs)) :to-be nil)
      (cl-weave:expect (%terminal-row-widths (second outputs))
                       :to-equal (loop repeat 10 collect 40))))
  (cl-weave:it "writes only changed cells for a sparse update"
    (let ((outputs
           (%composition-test-frames
            (list (lambda (screen)
                    (cl-tty-kit:screen-write-string screen 0 0 "first line"))
                  (lambda (screen)
                    (cl-tty-kit:screen-write-string screen 0 0 "first")))
            '((40 10) (40 10)))))
      (cl-weave:expect (second outputs)
                       :to-equal
                       (format nil "~A~C[0K" (cl-tty-kit:ansi-move-cursor 1 7)
                               #\Escape))))
  (cl-weave:it "clears the terminal again after its size changes"
    (let ((outputs
           (%composition-test-frames
            (loop repeat 3 collect (%draw-dense-composition-frame #\a 1))
            '((40 10) (30 10) (30 8)))))
      (cl-weave:expect
       (mapcar (lambda (output)
                 (search (cl-tty-kit:ansi-clear-screen) output))
               outputs)
       :to-equal '(0 0 0)))))
