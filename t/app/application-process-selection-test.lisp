(in-package #:ntop.test)

(defparameter *alpha-idle-processes*
  '((11 "beta" 110) (12 "beta" 120) (13 "gamma" 130) (10 "alpha" 100 nil)))

(defun %selection-after-alpha-idles (act)
  "Draw alpha first, call ACT with the session, and draw alpha last with no CPU usage.
Return the index and the key of the selection."
  (let ((session (%open-kill-target-session)))
    (cl-weave:expect (%table-session-highlighted-p session :process "alpha") :to-be t)
    (funcall act session)
    (%kill-target-collect session 2d0 *alpha-idle-processes*)
    (list (%table-session-index session :process) (%row-walk-selected session))))

(cl-weave:describe
 "process selection that the user did not make"
 (cl-weave:it
  "stays on the first row when the first process goes idle"
  (cl-weave:expect (%selection-after-alpha-idles #'identity) :to-equal '(0 nil)))
 (cl-weave:it
  "stays on the first row through a search and a sort"
  (dolist (keys '(("/" "a" "Escape") (#\I #\I) ("P" "P")))
    (cl-weave:expect
     (%selection-after-alpha-idles
      (lambda (session) (apply #'%table-session-press session keys)))
     :to-equal '(0 nil))))
 (cl-weave:it
  "is the kill target that the first drawn row shows"
  (let ((session (%open-kill-target-session)))
    (%kill-target-collect session 2d0 *alpha-idle-processes*)
    (cl-weave:expect (%kill-target-open session) :to-equal '(11))))
 (cl-weave:it
  "closes the branch of the first drawn row"
  (let ((session (%open-display-session '("t"))))
    (cl-weave:expect (%row-walk-selected session) :to-be nil)
    (cl-weave:expect (%display-shows-p session "childa") :to-be t)
    (%row-walk-undrawn session "Space")
    (%render-table-session session)
    (cl-weave:expect (%display-shows-p session "childa") :to-be nil))))

(cl-weave:describe
 "process selection that the user made"
 (cl-weave:it-each
     (("keys" (lambda (session) (%table-session-press session #\j #\k)))
      ("the wheel"
       (lambda (session)
         (%kill-target-act session :navigation :scroll-down)
         (%kill-target-act session :navigation :scroll-up)))
      ("a click"
       (lambda (session) (%table-session-click session :process :select-row 0)))
      ("a click that is not drawn yet"
       (lambda (session) (%kill-target-click-undrawn session 0))))
     "follows the process chosen with ~A"
     (input act)
   (declare (ignore input))
   (cl-weave:expect (%selection-after-alpha-idles (compile nil act))
                    :to-equal '(3 (:pid 10))))
 (cl-weave:it
  "follows the parent whose branch a click closed"
  (let ((session (%open-display-session '("t"))))
    (%table-session-click session :process :select-row 0)
    (cl-weave:expect (%display-shows-p session "childa") :to-be nil)
    (cl-weave:expect (%row-walk-selected session) :to-equal '(:pid 10))))
 (cl-weave:it
  "moves to the process on the same row when the chosen one ends"
  (let ((session (%open-kill-target-session)))
    (%table-session-press session #\j)
    (%kill-target-collect session 2d0 '((10 "alpha" 100) (12 "beta" 120)))
    (cl-weave:expect
     (list (%table-session-index session :process) (%row-walk-selected session))
     :to-equal '(1 (:pid 12)))
    (%kill-target-collect session 3d0 '((12 "beta" 120) (10 "alpha" 100)))
    (cl-weave:expect
     (list (%table-session-index session :process) (%row-walk-selected session))
     :to-equal '(0 (:pid 12))))))
