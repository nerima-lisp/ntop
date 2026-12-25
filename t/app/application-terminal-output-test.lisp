(in-package #:ntop.test)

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
(defun %terminal-output (text previous-text)
  "Return what a 12-column terminal receives for TEXT after PREVIOUS-TEXT, if any."
  (first (last (%composition-test-frames
                (loop for shown in (if previous-text (list previous-text text) (list text))
                      collect (let ((shown shown))
                                (lambda (screen)
                                  (cl-tty-kit:screen-write-string screen 0 0 shown))))
                '((12 1) (12 1))))))

(defun %printed-text (output)
  "Return OUTPUT without its escape sequences."
  (with-output-to-string (printed)
    (loop with index = 0
          while (< index (length output))
          do (cond
               ((char/= (char output index) #\Escape)
                (write-char (char output index) printed)
                (incf index))
               ((find (char output (1+ index)) "78") (incf index 2))
               (t (setf index (1+ (position-if #'alpha-char-p output :start index))))))))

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
  (cl-weave:it-each
      (((#x78 #x302 #x71 #x302 #x7A) nil) ((#xE01 #xE49 #xE32 #xE19) nil)
       ((#x3055 #x309A #x7A) nil) ((#x61 #x200D #x62) nil)
       ((#x1F469 #x200D #x1F4BB #x7A) nil) ((#x78 #x302 #x7A) "x z")
       ((#x3055 #x309A #x7A) "日z"))
      "writes the marks of ~S with their base"
      (codes previous)
    (let* ((text (map 'string #'code-char codes))
           (output (%terminal-output (ntop.ui::%cell-text text) previous))
           (changed (if previous (string-right-trim "z" text) text)))
      (cl-weave:expect (and (search changed (%printed-text output)) t) :to-be t)
      (cl-weave:expect (find ntop.ui:*glyph-spacer-char* output) :to-be nil)))
  (cl-weave:it "blanks a cluster whose right half another widget covers"
    (cl-weave:expect
     (and (search "a │" (first (%composition-test-frames
                                (list (lambda (screen)
                                        (cl-tty-kit:screen-write-string
                                         screen 0 0
                                         (ntop.ui::%cell-text
                                          (format nil "a~C~C" (code-char #x3055)
                                                  (code-char #x309A))))
                                        (cl-tty-kit:screen-write-string screen 2 0 "│")))
                                '((12 1)))))
          t)
     :to-be t))
  (cl-weave:it "adds a carriage return only where one is missing"
    (cl-weave:expect
     (with-output-to-string (output)
       (ntop.app.application::%write-terminal-diff
        (format nil "a~%b~C~%" #\Return) output))
     :to-equal
     (format nil "a~C~%b~C~%" #\Return #\Return))))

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
  (cl-weave:it "clears and repaints an unchanged frame after the terminal changed"
    (let* ((outputs nil)
           (composition
            (ntop.app.application:make-application-composition
             (ntop.shared.application:make-application-config)
             :draw-screen
             (lambda (screen &rest arguments)
               (declare (ignore arguments))
               (funcall (%draw-dense-composition-frame #\a 1) screen)
               nil))))
      (flet ((render ()
               (push (with-output-to-string (*standard-output*)
                       (funcall
                        (ntop.app.application:application-composition-render composition)
                        (ntop.app.domain:make-app-state :selected-widget :cpu)
                        (ntop.shared.application:make-application-config)
                        nil 40 10 nil))
                     outputs)))
        (render)
        (render)
        (funcall (ntop.app.application:application-composition-on-terminal-change
                  composition))
        (render))
      (destructuring-bind (repainted unchanged first) outputs
        (cl-weave:expect unchanged :to-equal "")
        (cl-weave:expect (search (cl-tty-kit:ansi-clear-screen) first) :to-be 0)
        (cl-weave:expect repainted :to-equal first))))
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

(defun %flag-letter-cell-p (cell)
  (and (characterp (first cell))
       (<= #x1F1E6 (char-code (first cell)) #x1F1FF)))
(defun %terminal-put (grid y x character style)
  "Put CHARACTER into GRID and damage the other half of any wide glyph it splits.
A mark joins the glyph before it.
Two flag letters in a row become one wide glyph."
  (let* ((width (cl-tty-kit:char-width character))
         (end (+ x width)))
    (when (and (zerop width) (plusp x))
      (let* ((base (if (eq :right (first (aref grid y (1- x)))) (- x 2) (1- x)))
             (cell (aref grid y base)))
        (setf (aref grid y base)
              (list (format nil "~A~C" (first cell) character) (second cell))))
      (return-from %terminal-put x))
    (unless (and (plusp width) (<= end (array-dimension grid 1)))
      (error "~S does not fit the terminal at row ~D, column ~D." character y x))
    (when (<= #x1F3FB (char-code character) #x1F3FF)
      (error "~S would merge with its neighbor at row ~D, column ~D." character y x))
    (when (eq :right (first (aref grid y x)))
      (setf (aref grid y (1- x)) '(:damaged)))
    (when (and (< end (array-dimension grid 1))
               (eq :right (first (aref grid y end))))
      (setf (aref grid y end) '(:damaged)))
    (setf (aref grid y x) (list character style))
    (when (and (%flag-letter-cell-p (aref grid y x))
               (plusp x)
               (%flag-letter-cell-p (aref grid y (1- x))))
      (setf (aref grid y (1- x)) (list (list (first (aref grid y (1- x))) character) style)
            (aref grid y x) (list :right style)))
    (when (= width 2)
      (setf (aref grid y (1+ x)) (list :right style)))
    end))
(defun %terminal-erase (grid y start)
  (when (and (< start (array-dimension grid 1))
             (eq :right (first (aref grid y start))))
    (setf (aref grid y (1- start)) '(:damaged)))
  (loop for x from start below (array-dimension grid 1)
        do (setf (aref grid y x) '(#\Space ""))))
(defun %terminal-replay (outputs columns rows)
  "Return the cells a COLUMNS by ROWS terminal shows after OUTPUTS."
  (let ((grid (make-array (list rows columns) :initial-element '(#\Space "")))
        (x 0) (y 0) (style "") (saved nil))
    (dolist (output outputs grid)
      (loop with index = 0
            while (< index (length output))
            for character = (char output index)
            do (case character
                 (#\Escape
                  (case (char output (1+ index))
                    (#\7 (setf saved (list x y style))
                     (incf index))
                    (#\8 (setf (values x y style) (values-list saved))
                     (incf index))
                    (t
                     (let* ((end (position-if #'alpha-char-p output :start index))
                            (parameters (subseq output (+ index 2) end)))
                       (ecase (char output end)
                         (#\H (destructuring-bind (&optional (row 1) (column 1))
                                  (mapcar #'parse-integer
                                          (remove "" (uiop:split-string
                                                      parameters :separator ";")
                                                  :test #'string=))
                                (setf y (1- row) x (1- column))))
                         (#\C (incf x (parse-integer parameters)))
                         (#\J (dotimes (row rows) (%terminal-erase grid row 0)))
                         (#\K (%terminal-erase grid y x))
                         (#\m (setf style (if (string= parameters "0") "" parameters))))
                       (setf index end)))))
                 (#\Return (setf x 0))
                 (#\Newline (incf y))
                 (t (setf x (%terminal-put grid y x character style))))
               (incf index)))))
(defun %expect-frames-shown-whole (draw-frames columns rows)
  "Expect every frame to look as if the terminal had shown nothing before it.
Return the terminal output of each frame."
  (let ((outputs (%composition-test-frames
                  draw-frames (loop repeat (length draw-frames)
                                    collect (list columns rows)))))
    (loop for draw in draw-frames
          for count from 1
          for shown = (%terminal-replay (subseq outputs 0 count) columns rows)
          for whole = (%terminal-replay
                       (%composition-test-frames
                        (list draw) (list (list columns rows)))
                       columns rows)
          unless (equalp shown whole)
            do (cl-weave:expect (list :frame count :shown shown)
                                :to-equal (list :frame count :shown whole)))
    outputs))
(defparameter *process-row-commands*
  '("WindowServer -daemon" "kernel_task" "mds_stores --index /System/Volumes"
    "sbcl --script run-tests.lisp" "coreaudiod" "/usr/libexec/trustd --agent"
    "python3 scripts/check-local.py"))
(defun %draw-process-rows (order)
  "Return a drawer of a 120-column colored table listing the rows in ORDER.
Only the first eight processes are busy, as on an ordinary machine."
  (lambda (screen)
    (loop for id in order
          for y from 0
          for load = (if (< id 8) id 0)
          do (loop for (x color text)
                   in (list (list 0 8 "│")
                            (list 1 3 (format nil "~7D" (+ 10000 (mod (* id 7919) 90000))))
                            (list 8 6 (format nil "  ~40A" (elt *process-row-commands* (mod id 7))))
                            (list 50 2 (format nil "~14,1F%" (/ (* load 37) 10)))
                            (list 65 5 (format nil "~14,1F%" (/ (* load 53) 10)))
                            (list 80 4 (format nil "~12DKiB/s" (* load 611)))
                            (list 97 7 (format nil "  ~20A" "running"))
                            (list 119 8 "│"))
                   do (cl-tty-kit:screen-write-string
                       screen x y text :style (list (list :fg color)))))))
(defun %compose-without-emoji-sequences (text)
  "Compose TEXT without the characters that make %TERMINAL-PUT merge two emoji."
  (ntop.ui::%cell-text
   (remove-if (lambda (character) (find (char-code character) '(#x200D #x1F3FD)))
              text)))
(defun %random-overlay-frames (count columns rows more-codes compose)
  "Return COUNT drawers whose random texts overlay and split one another.
The texts use the characters of MORE-CODES beside the usual ones and pass COMPOSE."
  (let ((random (sb-ext:seed-random-state 15))
        (characters (concatenate 'string "ab  日本カ😀"
                                 (mapcar #'code-char
                                         (append '(#x301 #x3099 #xFE0F #x200D #xFFFF #x1F3FD)
                                                 more-codes))))
        (writes nil))
    (loop repeat count
          collect
          (progn
            (loop repeat (1+ (random 3 random))
                  do (let* ((text (funcall
                                   compose
                                   (map-into (make-string (1+ (random 6 random)))
                                            (lambda ()
                                              (char characters
                                                    (random (length characters) random))))))
                            (width (loop for character across text
                                         sum (max 1 (cl-tty-kit:char-width character)))))
                       (push (list (random (- columns width -1) random)
                                   (random rows random)
                                   text
                                   (nth (random 3 random) '(nil (:fg 1) (:bg 4))))
                             writes)))
            (setf writes (subseq writes 0 (min 12 (length writes))))
            (let ((shown (reverse writes)))
              (lambda (screen)
                (loop for (x y text style) in shown
                      do (cl-tty-kit:screen-write-string
                          screen x y text :style style))))))))

(cl-weave:describe "terminal updates"
  (cl-weave:it "writes far less than a full repaint when colored rows are reordered"
    (let* ((order (loop for id below 40 collect id))
           (outputs (%expect-frames-shown-whole
                     (list (%draw-process-rows order)
                           (%draw-process-rows (reverse order)))
                     120 40)))
      (cl-weave:expect (length (second outputs))
                       :to-be-less-than (* 7/10 (length (first outputs))))))
  (cl-weave:it "writes nothing for an unchanged frame"
    (let ((draw (%draw-process-rows '(1 2 3))))
      (cl-weave:expect (second (%expect-frames-shown-whole (list draw draw) 120 40))
                       :to-equal "")))
  (cl-weave:it-each
      (("日本" "a") ("日本" "a 本") ("a" "日本") ("日本" " 日本") ("ab日" "a日b")
       ("カ゛" "カ") ("😀x" "x😀") ("日" ""))
      "leaves no half of a wide character behind"
      (before after)
    (flet ((draw (text)
             (lambda (screen)
               (cl-tty-kit:screen-fill screen #\Space :style '(:bg 4))
               (cl-tty-kit:screen-write-string screen 2 0 text :style '(:bg 4)))))
      (let ((outputs (%expect-frames-shown-whole
                      (list (draw before) (draw after) (draw before)) 40 4)))
        (cl-weave:expect (length (second outputs)) :to-be-less-than 60))))
  (cl-weave:it "moves the cursor over the new last column of a longer cluster"
    (flet ((draw (text)
             (lambda (screen)
               (cl-tty-kit:screen-write-string
                screen 0 0 (ntop.ui::%cell-text text)))))
      (let ((nine (format nil "~C~v@{~A~:*~}" (code-char #x924) 8
                          (map 'string #'code-char '(#x94D #x924))))
            (more (map 'string #'code-char '(#x94D #x924))))
        (cl-weave:expect
         (length (%expect-frames-shown-whole
                  (list (draw (concatenate 'string nine "xy"))
                        (draw (concatenate 'string nine more "z"))
                        (draw (concatenate 'string nine "xy")))
                  20 2))
         :to-be 3))))
  (cl-weave:it-each ((1 1) (1 2) (1 3) (1 4) (8 1) (8 2) (8 3) (8 4))
      "keeps the columns around a cluster at ~D that the terminal counts as ~D"
      (start counted)
    (let ((cluster (map 'string #'code-char '(#x1F44D #xFE0F #x1F3FD))))
      (destructuring-bind (before after)
          (%composition-test-frames
           (list (lambda (screen) (cl-tty-kit:screen-fill screen #\-))
                 (lambda (screen)
                   (cl-tty-kit:screen-fill screen #\+)
                   (ntop.ui:write-text screen start 0 cluster)))
           '((12 2) (12 2)))
        (let* ((at (search cluster after))
               (drawn (concatenate 'string (subseq after 0 at)
                                   (make-string counted :initial-element #\?)
                                   (subseq after (+ at (length cluster)))))
               (grid (%terminal-replay (list before drawn) 12 2)))
          (cl-weave:expect
           (loop for y below 2
                 collect (map 'string #'first
                              (loop for x below 12 collect (aref grid y x))))
           :to-equal
           (list (concatenate 'string
                              (make-string start :initial-element #\+)
                              (make-string counted :initial-element #\?)
                              (make-string (- 4 counted) :initial-element #\Space)
                              (make-string (- 8 start) :initial-element #\+))
                 (make-string 12 :initial-element #\+)))))))
  (cl-weave:it "blanks a wide character whose right half another widget covers"
    (flet ((draw (border)
             (lambda (screen)
               (cl-tty-kit:screen-write-string screen 0 0 "日本語")
               (when border
                 (cl-tty-kit:screen-write-string screen 3 0 border)))))
      (let ((outputs (%expect-frames-shown-whole
                      (list (draw nil) (draw "│") (draw nil)) 20 2)))
        (cl-weave:expect
         (map 'list #'first
              (loop with grid = (%terminal-replay (subseq outputs 0 2) 20 2)
                    for x below 6 collect (aref grid 0 x)))
         :to-equal '(#\日 :right #\Space #\│ #\語 :right)))))
  (cl-weave:it-each
      (((#x1F44D #x1F3FD) (#x1F44D :right #x20 #x20 #x78))
       ((#x1F1EF) (#x20 #x78 #x20 #x20 #x20))
       ((#x1F1EF #x1F1F5 #x1F1FA) ((#x1F1EF #x1F1F5) :right #x20 #x78 #x20)))
      "keeps whole flags and blanks what would merge into another glyph"
      (codes expected)
    (let* ((text (format nil "~{~C~}x" (mapcar #'code-char codes)))
           (grid (%terminal-replay
                  (%expect-frames-shown-whole
                   (list (lambda (screen)
                           (cl-tty-kit:screen-write-string screen 0 0 text)))
                   20 2)
                  20 2)))
      (cl-weave:expect (loop for x below 5 collect (first (aref grid 0 x)))
                       :to-equal (loop for cell in expected
                                       collect (typecase cell
                                                 (integer (code-char cell))
                                                 (list (mapcar #'code-char cell))
                                                 (t cell))))))
  (cl-weave:it "clears and repaints only the frames that change a flag"
    (flet ((draw (x flag style count)
             (lambda (screen)
               (cl-tty-kit:screen-fill screen #\x)
               (cl-tty-kit:screen-write-string screen 0 1 (princ-to-string count))
               (cl-tty-kit:screen-write-string
                screen x 2 (map 'string #'code-char flag) :style style))))
      (let* ((japan '(#x1F1EF #x1F1F5))
             (outputs (%expect-frames-shown-whole
                       (list (draw 5 japan nil 1) (draw 5 japan nil 2)
                             (draw 5 '(#x1F1EF #x1F1F2) nil 2) (draw 6 japan nil 2)
                             (draw 6 japan '((:bg 4)) 2) (draw 6 '(#x78) nil 2)
                             (draw 6 '(#x78) nil 3))
                       40 4)))
        (cl-weave:expect (loop for output in outputs
                               collect (search (cl-tty-kit:ansi-clear-screen) output))
                         :to-equal '(0 nil 0 0 0 0 nil))
        (cl-weave:expect (length (second outputs)) :to-be-less-than 20))))
  (cl-weave:it "keeps a wide character that ends in the last column"
    (let ((grid (%terminal-replay
                 (%expect-frames-shown-whole
                  (list (lambda (screen) (cl-tty-kit:screen-fill screen #\x))
                        (lambda (screen)
                          (cl-tty-kit:screen-write-string screen 18 0 "日")))
                  20 2)
                 20 2)))
      (cl-weave:expect (list (first (aref grid 0 18)) (first (aref grid 0 19)))
                       :to-equal '(#\日 :right))))
  (cl-weave:it-each ((nil identity) ((#x1F1EF #x1F1F5) identity)
                     ((#x302 #x302 #x309A #x309A #x94D #x924)
                      %compose-without-emoji-sequences))
      "shows random overlapping frames as a full repaint would"
      (more-codes compose)
    (%expect-frames-shown-whole
     (%random-overlay-frames 200 24 4 more-codes compose) 24 4)))
