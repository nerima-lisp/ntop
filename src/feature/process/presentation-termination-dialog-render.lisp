(in-package #:ntop.process.presentation)

;; Source: btm 0.15.0 src/canvas.rs and src/canvas/dialogs/process_kill_dialog.rs,
;; laid out as ratatui 0.30 does with Flex::Center and Flex::SpaceEvenly.
(defconstant +dialog-maximum-width+ 100)
(defconstant +dialog-padded-screen-size+ 100)
(defconstant +dialog-screen-padding+ 5)
(defconstant +simple-choice-width+ 3)

(defparameter *process-dialog-close-title* " Esc to close ")

(defstruct (process-dialog-layout
            (:constructor %make-process-dialog-layout
                (frame lines text-area choices-area)))
  frame
  lines
  text-area
  choices-area)

(defun %dialog-centered-offset (available size)
  (max 0 (ceiling (- available size) 2)))

(defun %dialog-even-offsets (available sizes)
  "Return where each of SIZES starts when the space left in AVAILABLE is shared evenly."
  (let ((space (/ (max 0 (- available (reduce #'+ sizes)))
                  (1+ (length sizes)))))
    (loop for size in sizes
          for count from 1
          collect (floor (+ used (* count space) 1/2))
          sum size into used)))

(defun %dialog-drawn-text (text)
  "Return TEXT without its control characters, which btm does not draw."
  (remove :cc text :key #'sb-unicode:general-category))

(defun %dialog-words (text)
  "Return each word of TEXT as a pair of the spaces before it and the word."
  (loop for start = 0 then end
        for word-start = (position #\Space text :start start :test #'char/=)
        while word-start
        for end = (or (position #\Space text :start word-start) (length text))
        collect (cons (subseq text start word-start)
                      (subseq text word-start end))))

(defun %dialog-word-pieces (word width)
  "Cut WORD into pieces of at most WIDTH cells.
Only the base is left of a cluster that is wider, and nothing when that is too."
  (loop with rest = word
        until (or (zerop width) (zerop (length rest)))
        append (multiple-value-bind (piece end)
                   (ntop.ui:truncate-table-text rest width :base-p t)
                 (setf rest (subseq rest end))
                 (unless (zerop (length piece)) (list piece)))))

(defun %dialog-wrapped-lines (text width)
  "Break TEXT into lines of at most WIDTH cells, dropping the spaces where it breaks."
  (let ((lines nil)
        (line nil))
    (loop for (spaces . word) in (%dialog-words (%dialog-drawn-text text))
          do (loop for piece in (%dialog-word-pieces word width)
                   for gap = spaces then ""
                   for joined = (if line (concatenate 'string line gap piece) piece)
                   do (cond
                        ((<= (ntop.ui:chart-text-width joined) width)
                         (setf line joined))
                        (t (push line lines)
                           (setf line piece)))))
    (when line (push line lines))
    (nreverse lines)))

(defun %process-dialog-frame (rectangle content-height)
  (flet ((padding (size)
           (if (>= size +dialog-padded-screen-size+) +dialog-screen-padding+ 0)))
    (let* ((columns (ntop.ui:rectangle-width rectangle))
           (rows (ntop.ui:rectangle-height rectangle))
           (margin-x (padding columns))
           (margin-y (padding rows))
           (available-width (- columns (* 2 margin-x)))
           (available-height (- rows (* 2 margin-y)))
           (width (min available-width +dialog-maximum-width+))
           (height (min available-height (+ content-height 2))))
      (ntop.ui:make-rectangle
       :x (+ (ntop.ui:rectangle-x rectangle) margin-x
             (%dialog-centered-offset available-width width))
       :y (+ (ntop.ui:rectangle-y rectangle) margin-y
             (%dialog-centered-offset available-height height))
       :width width
       :height height))))

(defun %process-dialog-inner-width (rectangle)
  (max 0 (- (ntop.ui:rectangle-width (%process-dialog-frame rectangle 0)) 2)))

(defun %process-dialog-inner-area (frame y height)
  (ntop.ui:make-rectangle
   :x (1+ (ntop.ui:rectangle-x frame))
   :y (+ (ntop.ui:rectangle-y frame) 1 y)
   :width (max 0 (- (ntop.ui:rectangle-width frame) 2))
   :height height))

(defun %process-dialog-row-heights (available line-count choice-rows)
  "Share AVAILABLE rows between the message and its choices."
  (let ((text-rows
          (if (= choice-rows 1)
              (min line-count (max 0 (1- available)))
              (min line-count (ceiling available 2)))))
    (values text-rows (max 0 (min choice-rows (- available text-rows))))))

(defun process-termination-dialog-layout (state sample rectangle)
  "Return where the message and the choices of the kill dialog are drawn in RECTANGLE."
  (let* ((lines (%dialog-wrapped-lines (%process-termination-message state)
                                       (%process-dialog-inner-width rectangle)))
         (choice-rows
           (if (eq (process-termination-dialog-state-mode state) :simple)
               1
               (length (process-termination-dialog-choices state sample))))
         (frame (%process-dialog-frame rectangle
                                       (+ (length lines) choice-rows 3)))
         (inner-height (max 0 (- (ntop.ui:rectangle-height frame) 2))))
    (multiple-value-bind (text-rows visible-choice-rows)
        (%process-dialog-row-heights inner-height (length lines) choice-rows)
      (destructuring-bind (text-y choices-y)
          (%dialog-even-offsets inner-height
                                (list text-rows visible-choice-rows))
        (%make-process-dialog-layout
         frame lines
         (%process-dialog-inner-area frame text-y text-rows)
         (%process-dialog-inner-area frame choices-y visible-choice-rows))))))

(defun process-termination-dialog-page-size (state sample columns rows)
  "Return how many choices a page of the kill dialog shows."
  (ntop.ui:rectangle-height
   (process-dialog-layout-choices-area
    (process-termination-dialog-layout
     state sample
     (ntop.ui:make-rectangle :x 0 :y 0 :width columns :height rows)))))

(defun %draw-process-dialog-frame (target frame title)
  (let* ((x (ntop.ui:rectangle-x frame))
         (y (ntop.ui:rectangle-y frame))
         (inner-width (- (ntop.ui:rectangle-width frame) 2))
         (right (+ x inner-width 1))
         (bottom (+ y (ntop.ui:rectangle-height frame) -1))
         (line (make-string inner-width :initial-element #\─))
         (close-title
           (ntop.ui:truncate-table-text *process-dialog-close-title* inner-width)))
    (flet ((draw (x y text role)
             (ntop.ui:draw-table-text target x y text role)))
      (draw x y (format nil "┌~A┐" line) :border)
      (loop for row from (1+ y) below bottom
            do (draw x row "│" :border)
               (draw right row "│" :border))
      (draw x bottom (format nil "└~A┘" line) :border)
      (draw (1+ x) y (ntop.ui:truncate-table-text title inner-width) :title)
      (draw (- right (length close-title)) y close-title :title))))

(defun %draw-process-dialog-lines (target area lines)
  (let ((width (ntop.ui:rectangle-width area)))
    (loop for line in lines
          for y from (ntop.ui:rectangle-y area)
          repeat (ntop.ui:rectangle-height area)
          do (ntop.ui:draw-table-text
              target
              (+ (ntop.ui:rectangle-x area)
                 (max 0 (- (floor width 2)
                           (floor (ntop.ui:chart-text-width line) 2))))
              y line :normal))))

(defun %draw-process-termination-choice (target x y width choice index selected-index)
  "Draw CHOICE and return its clickable area."
  (ntop.ui:draw-table-text target x y
                           (ntop.ui:truncate-table-text (cdr choice) width)
                           (if (= index selected-index) :selected :normal))
  (ntop.ui:make-clickable-area
   :rectangle (ntop.ui:make-rectangle :x x :y y :width width :height 1)
   :action :kill-choice
   :value index))

(defun %draw-simple-process-termination-choices (target area choices selected-index)
  (when (plusp (ntop.ui:rectangle-height area))
    (loop with width = (ntop.ui:rectangle-width area)
          for choice in choices
          for index from 0
          for offset in (%dialog-even-offsets
                         width
                         (mapcar (constantly +simple-choice-width+) choices))
          for visible-width = (min +simple-choice-width+ (- width offset))
          when (plusp visible-width)
            collect (%draw-process-termination-choice
                     target
                     (+ (ntop.ui:rectangle-x area) offset)
                     (ntop.ui:rectangle-y area)
                     visible-width choice index selected-index))))

(defun %draw-signal-choices (target area choices selection-state)
  (let* ((width (min (ntop.ui:rectangle-width area)
                     (loop for (nil . label) in choices
                           maximize (length label))))
         (x (+ (ntop.ui:rectangle-x area)
               (%dialog-centered-offset (ntop.ui:rectangle-width area) width))))
    (multiple-value-bind (start end)
        (ntop.ui:table-visible-window selection-state (length choices)
                                      (ntop.ui:rectangle-height area))
      (loop for index from start below end
            for choice in (nthcdr start choices)
            for y from (ntop.ui:rectangle-y area)
            collect (%draw-process-termination-choice
                     target x y width choice index
                     (ntop.ui:table-state-selected-index selection-state))))))

(defun %draw-process-dialog-scroll-bar (target frame item-count visible-count selected-index)
  (ntop.ui:draw-scroll-bar
   target
   (ntop.ui:make-rectangle
    :x (ntop.ui:rectangle-x frame)
    :y (1+ (ntop.ui:rectangle-y frame))
    :width (1- (ntop.ui:rectangle-width frame))
    :height (- (ntop.ui:rectangle-height frame) 2))
   item-count visible-count selected-index))

(defun %process-dialog-drawable-p (frame)
  (and (>= (ntop.ui:rectangle-width frame) 3)
       (>= (ntop.ui:rectangle-height frame) 3)))

(defun %draw-process-termination-dialog (target rectangle state sample)
  (let* ((layout (process-termination-dialog-layout state sample rectangle))
         (frame (process-dialog-layout-frame layout))
         (area (process-dialog-layout-choices-area layout))
         (simple-p (eq (process-termination-dialog-state-mode state) :simple))
         (choices (process-termination-dialog-choices state sample))
         (selection-state (process-termination-dialog-state-selection-state state)))
    (when (%process-dialog-drawable-p frame)
      (%draw-process-dialog-frame
       target frame (if simple-p " Confirm Kill Process " " Select Signal "))
      (%draw-process-dialog-lines
       target
       (process-dialog-layout-text-area layout)
       (process-dialog-layout-lines layout))
      (if simple-p
          (%draw-simple-process-termination-choices
           target area choices
           (ntop.ui:table-state-selected-index selection-state))
          (prog1 (%draw-signal-choices target area choices selection-state)
            (%draw-process-dialog-scroll-bar
             target frame (length choices) (ntop.ui:rectangle-height area)
             (ntop.ui:table-state-selected-index selection-state)))))))

(defun %process-termination-error-lines (state error-message)
  (list (format nil "Failed to kill process ~A (~D):"
                (process-termination-dialog-state-process-name state)
                (or (process-termination-dialog-state-failed-pid state)
                    (first
                     (ntop.process.application:process-termination-state-target-pids
                      (process-termination-dialog-state-termination-state state)))))
        error-message
        "Please press ENTER or ESC to close this dialog."))

(defun %draw-process-termination-error-dialog (target rectangle state error-message)
  (let* ((width (%process-dialog-inner-width rectangle))
         (lines (loop for line in (%process-termination-error-lines state error-message)
                      append (%dialog-wrapped-lines line width)))
         (frame (%process-dialog-frame rectangle (+ (length lines) 2)))
         (inner-height (max 0 (- (ntop.ui:rectangle-height frame) 2)))
         (text-rows (min (length lines) inner-height)))
    (when (%process-dialog-drawable-p frame)
      (%draw-process-dialog-frame target frame " Error ")
      (%draw-process-dialog-lines
       target
       (%process-dialog-inner-area
        frame (%dialog-centered-offset inner-height text-rows) text-rows)
       lines)
      nil)))

(ntop.ui:define-widget :process-termination-dialog
    (target rectangle state config sample)
  (declare (ignore config))
  (ntop.ui:draw-table-background target rectangle :normal)
  (let ((error-message (process-termination-dialog-state-error-message state)))
    (if error-message
        (%draw-process-termination-error-dialog target rectangle state error-message)
        (%draw-process-termination-dialog target rectangle state sample))))
