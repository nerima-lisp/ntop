(in-package #:ntop.test)

(cl-weave:describe "Sample schedule"
  (cl-weave:it-each
   ((0 3 7/10 3 0)
    (0 3 7/10 37/10 1)
    (1 3 7/10 13/2 5)
    (9 3 7/10 13/2 9))
   "selects from slot ~S with origin ~S, period ~S, and time ~S"
   (next-index origin period now expected)
   (cl-weave:expect
    (ntop.app.domain:latest-due-sample-index next-index origin period now)
    :to-equal expected))

  (cl-weave:it-each
   ((-1 3 7/10 13/2)
    (1 3 -1/2 13/2))
   "rejects slot ~S with origin ~S, period ~S, and time ~S"
   (next-index origin period now)
   (cl-weave:expect
    (lambda ()
      (apply #'ntop.app.domain:latest-due-sample-index
             (list next-index origin period now)))
    :to-throw 'type-error)))
