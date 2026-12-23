(in-package #:ntop.app.domain)

(declaim (ftype (function ((integer 0) real (real (0)) real) (values (integer 0) &optional))
                latest-due-sample-index))

(defun latest-due-sample-index (next-index origin period now)
  "Return the slot to run when slot NEXT-INDEX of the grid ORIGIN + K * PERIOD is next.
Slots that fell due before the latest one are dropped, and the result is never lower than
NEXT-INDEX, so no slot runs twice."
  (max next-index (values (floor (- now origin) period))))
