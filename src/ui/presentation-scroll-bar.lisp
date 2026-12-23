(in-package #:ntop.ui)

;; Source: btm 0.15.0 src/canvas/components/scroll_bar.rs and
;; ratatui-widgets 0.3.2 src/scrollbar.rs (part_lengths).
(defun %scroll-bar-round (numerator denominator)
  (floor (+ numerator (floor denominator 2)) denominator))

(defun scroll-bar-thumb (height item-count viewport-rows selected-index)
  "Return the thumb start and length, both in track cells, and the track length.
The start is NIL when no scroll bar is drawn.  The track excludes the two arrows,
which exist only when HEIGHT is at least three."
  (if (or (zerop height) (<= item-count viewport-rows))
      (values nil 0 0)
      (let* ((track (if (>= height 3) (- height 2) height))
             (total (max 1 (+ item-count -1 viewport-rows)))
             (length (min track
                          (max 1 (%scroll-bar-round (* viewport-rows track) total))))
             (start (min (- track length)
                         (%scroll-bar-round (* selected-index track) total))))
        (values start length track))))

(defun scroll-bar-cells (height item-count viewport-rows selected-index)
  "Return HEIGHT characters from top to bottom, or NIL when no bar is drawn."
  (multiple-value-bind (start length track)
      (scroll-bar-thumb height item-count viewport-rows selected-index)
    (when start
      (let ((body (loop for index below track
                        collect (if (< (1- start) index (+ start length))
                                    #\█
                                    #\Space))))
        (if (= track height)
            body
            (append (list #\▲) body (list #\▼)))))))

(defun draw-scroll-bar (target rectangle item-count viewport-rows selected-index)
  "Draw a scroll bar in the rightmost column of RECTANGLE."
  (when (plusp (rectangle-width rectangle))
    (let ((x (+ (rectangle-x rectangle) (rectangle-width rectangle) -1)))
      (loop for cell in (scroll-bar-cells (max 0 (rectangle-height rectangle))
                                          item-count
                                          viewport-rows
                                          selected-index)
            for y from (rectangle-y rectangle)
            unless (char= cell #\Space)
              do (draw-table-text target x y (string cell) :scroll-bar)))))
