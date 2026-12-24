(in-package #:ntop.test)

(defun %basic-layout-heights (rows cpu-height memory-rows)
  (let ((layout (ntop.ui:layout-widgets 80 rows :mode :basic
                                                :cpu-height cpu-height
                                                :memory-rows memory-rows)))
    (loop for widget in '(:cpu :memory :basic-table-arrows :process)
          collect (ntop.ui:rectangle-height (layout-test-rectangle layout widget)))))

;; Heights computed by ratatui-core 0.1.2 for the constraints in
;; btm 0.15.0 src/canvas.rs, for terminals from one row upward.
(cl-weave:describe "Basic layout heights"
  (cl-weave:it-each
      (((1 2)
        ((0 0 0 1) (0 0 0 2) (0 0 0 3) (0 0 0 4) (0 0 0 5) (0 1 0 5) (1 0 1 5)
         (1 1 1 5) (1 2 1 5) (1 2 2 5) (1 2 2 6)))
       ((4 2)
        ((0 0 0 1) (0 0 0 2) (0 0 0 3) (0 0 0 4) (0 0 0 5) (0 1 0 5) (1 0 1 5)
         (1 1 1 5) (1 2 1 5) (2 1 2 5) (2 2 2 5) (3 2 2 5) (4 2 2 5) (4 2 2 6)))
       ((3 3)
        ((0 0 0 1) (0 0 0 2) (0 0 0 3) (0 0 0 4) (0 0 0 5) (0 1 0 5) (1 0 1 5)
         (1 1 1 5) (1 2 1 5) (2 1 2 5) (2 2 2 5) (3 2 2 5) (3 3 2 5) (3 3 2 6)))
       ((9 4)
        ((0 0 0 1) (0 0 0 2) (0 0 0 3) (0 0 0 4) (0 0 0 5) (0 1 0 5) (1 0 1 5)
         (1 1 1 5) (1 2 1 5) (2 1 2 5) (2 2 2 5) (3 2 2 5) (3 3 2 5) (4 3 2 5)
         (4 4 2 5) (5 4 2 5) (6 4 2 5) (7 4 2 5) (8 4 2 5) (9 4 2 5) (9 4 2 6))))
      "shares the rows like btm 0.15.0 for CPU and memory heights ~S"
      (heights expected)
    (cl-weave:expect
     (loop for rows from 1 to (length expected)
           collect (apply #'%basic-layout-heights rows heights))
     :to-equal expected)))
