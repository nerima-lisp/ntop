(in-package #:ntop.test)

(defun %scroll-bar-column (height item-count selected-index)
  (coerce (or (ntop.ui:scroll-bar-cells height item-count 2 selected-index)
              (make-list height :initial-element #\Space))
          'string))

(defun %scroll-bar-right-column (screen x first-row last-row)
  (coerce (loop for row from first-row to last-row
                collect (cl-tty-kit:cell-char (cl-tty-kit:screen-cell screen x row)))
          'string))

(cl-weave:describe "Table scroll bar"
  (cl-weave:it "shows only the thumb at height one"
    (cl-weave:expect (%scroll-bar-column 1 3 0) :to-equal "█"))
  (cl-weave:it "omits the arrows at height two with the thumb at the top"
    (cl-weave:expect (%scroll-bar-column 2 3 0) :to-equal "█ "))
  (cl-weave:it "omits the arrows at height two with the thumb at the bottom"
    (cl-weave:expect (%scroll-bar-column 2 3 2) :to-equal " █"))
  (cl-weave:it "fills the one-cell track at height three"
    (cl-weave:expect (%scroll-bar-column 3 3 0) :to-equal "▲█▼"))
  (cl-weave:it "starts the thumb below the upper arrow"
    (cl-weave:expect (%scroll-bar-column 4 3 0) :to-equal "▲█ ▼"))
  (cl-weave:it "ends the thumb above the lower arrow"
    (cl-weave:expect (%scroll-bar-column 4 3 2) :to-equal "▲ █▼"))
  (cl-weave:it "draws nothing when every row fits"
    (cl-weave:expect (%scroll-bar-column 3 2 0) :to-equal "   "))
  (cl-weave:it "draws nothing without rows or height"
    (cl-weave:expect (%scroll-bar-column 3 0 0) :to-equal "   ")
    (cl-weave:expect (ntop.ui:scroll-bar-cells 0 3 2 0) :to-equal nil))

  (cl-weave:it-each
   ((5 3 3 0 (nil 0 0))
    (1 1 0 0 (0 1 1))
    (1 3 2 2 (0 1 1))
    (12 20 10 5 (2 3 10))
    (12 20 10 19 (7 3 10)))
   "places the thumb for height ~D, ~D rows, ~D visible, and selection ~D"
   (height item-count viewport-rows selected-index expected)
   (cl-weave:expect
    (multiple-value-list
     (ntop.ui:scroll-bar-thumb height item-count viewport-rows selected-index))
    :to-equal expected))

  (cl-weave:it "draws the bar only in the rightmost column of its rectangle"
    (let ((screen (cl-tty-kit:make-screen 6 6)))
      (ntop.ui:draw-scroll-bar
       screen (ntop.ui:make-rectangle :x 1 :y 1 :width 3 :height 4) 3 2 0)
      (cl-weave:expect (loop for x below 6
                             collect (%scroll-bar-right-column screen x 0 5))
                       :to-equal
                       '("      " "      " "      " " ▲█ ▼ " "      " "      "))))
  (cl-weave:it-each
   ((0 3) (1 0))
   "draws nothing in an area of width ~D and height ~D"
   (width height)
   (let ((screen (cl-tty-kit:make-screen 3 3)))
     (ntop.ui:draw-scroll-bar
      screen (ntop.ui:make-rectangle :x 1 :y 0 :width width :height height) 9 1 0)
     (cl-weave:expect (loop for x below 3
                            collect (%scroll-bar-right-column screen x 0 2))
                      :to-equal '("   " "   " "   ")))))
