(in-package #:ntop.test)

(cl-weave:describe "Help search style"
  (cl-weave:it-each
      (((:bold) t) (nil nil))
      "keeps the weight of a matched line drawn with ~S"
      (line-style bold-p)
    (let ((screen (cl-tty-kit:make-screen 12 1)))
      (ntop.app.presentation::%help-write-line
       screen 0 0 12 "CPU widget" line-style '(0 . 3) '(:reverse))
      (let ((matched (cl-tty-kit:cell-style (cl-tty-kit:screen-cell screen 0 0)))
            (rest (cl-tty-kit:cell-style (cl-tty-kit:screen-cell screen 5 0))))
        (cl-weave:expect (and (member :reverse matched) t) :to-be t)
        (cl-weave:expect (and (member :bold matched) t) :to-be bold-p)
        (cl-weave:expect (member :reverse rest) :to-equal nil)))))

(cl-weave:describe "Help search match"
  (cl-weave:it-each
      (("aaa" (("aaa bbb" (0 . 3)) ("ccc aaa" nil)))
       ("BBB C" (("aaa bbb" (4 . 7)) ("ccc aaa" (0 . 1))))
       ("c a" (("aaa bbb" nil) ("ccc aaa" (2 . 5))))
       ("" (("aaa bbb" nil) ("ccc aaa" nil)))
       ("x" (("aaa bbb" nil) ("ccc aaa" nil))))
      "finds the first ~S of a wrapped line as btm does: ~S"
      (needle expected)
    (cl-weave:expect
     (ntop.app.presentation::%help-wrap-match "aaa bbb ccc aaa" needle 7)
     :to-equal expected)))

(defun %help-search-after (query &rest actions)
  "Return the query and cursor after ACTIONS in a help search for QUERY."
  (let ((state (ntop.app.presentation:make-help-state
                :query query :search-active-p t)))
    (loop for (kind value) in actions
          do (setf state (ntop.app.presentation:help-state-transition
                          state (ntop.app.domain:make-app-action
                                 :kind kind :value value))))
    (list (ntop.app.presentation:help-state-query state)
          (ntop.app.presentation::help-state-cursor-index state))))

(defun %help-search-row (query cursor width)
  "Return the search line of WIDTH columns and the columns drawn as the cursor."
  (let ((screen (cl-tty-kit:make-screen 40 1)))
    (ntop.app.presentation::%help-draw-search-line
     screen 0 0 width
     (ntop.app.presentation:make-help-state
      :query query :cursor-index cursor :search-active-p t)
     '(:bold) nil '(:reverse))
    (list (string-right-trim " " (cl-tty-kit:screen-row-string screen 0))
          (loop for x below 40
                when (equal '(:reverse)
                            (cl-tty-kit:cell-style
                             (cl-tty-kit:screen-cell screen x 0)))
                  collect x))))

(cl-weave:describe "help search editing"
  (cl-weave:it-each
      (("abc" ((:navigation :left)) ("abc" 2))
       ("abc" ((:navigation :right)) ("abc" 3))
       ("abc" ((:search :cursor-start) (:navigation :left)) ("abc" 0))
       ("abc" ((:search :cursor-start) (:navigation :right)) ("abc" 1))
       ("abc" ((:search :cursor-start) (:search :cursor-end)) ("abc" 3))
       ("abc" ((:navigation :left) (:search "x")) ("abxc" 3))
       ("abc" ((:navigation :left) (:search :delete-backward)) ("ac" 1))
       ("abc" ((:navigation :left) (:search :delete-forward)) ("ab" 2))
       ("abc" ((:search :delete-forward)) ("abc" 3))
       ("abc" ((:search :cursor-start) (:search :delete-backward)) ("abc" 0))
       ("ab cd" ((:navigation :left) (:search :delete-word-backward)) ("ab d" 3))
       ("ab　cd" ((:search :delete-word-backward)) ("ab　" 3))
       ("ab　" ((:search :delete-word-backward)) ("" 0))
       ("abc" ((:navigation :left) (:search :clear)) ("" 0))
       ("abc" ((:navigation :left) (:search :submit) (:navigation :left)
               (:search :help) (:search "x"))
        ("abxc" 3))
       ("a👍🏽b" ((:navigation :left) (:navigation :left)) ("a👍🏽b" 1))
       ("a👍🏽b" ((:navigation :left) (:navigation :left) (:search :delete-forward))
        ("ab" 1))
       ("a👍🏽b" ((:navigation :left) (:search :delete-backward)) ("ab" 1))
       ("👍🏽b" ((:search :cursor-start) (:navigation :right)) ("👍🏽b" 2))
       ("🏽" ((:search :cursor-start) (:search "👍")) ("👍🏽" 2)))
      "edits ~S with ~S into ~S"
      (query actions expected)
    (cl-weave:expect (apply #'%help-search-after query actions)
                     :to-equal expected))

  (cl-weave:it-each
      (("abc" 3 40 ("Search: abc" (11)))
       ("abc" 1 40 ("Search: abc" (9)))
       ("界x" 0 40 ("Search: 界 x" (8 9)))
       ("" 0 40 ("Search:   Type to search, Esc to close" (8)))
       ("abcdef" 6 11 ("Search: abc" ()))
       ("abcdef" 2 11 ("Search: abc" (10)))
       ("a界" 0 10 ("Search: a" (8)))
       ("a界b" 1 10 ("Search: a" ()))
       ("👍🏽b" 2 40 ("Search: 👍 b" (10)))
       ("abc" 3 4 ("Sear" ())))
      "draws ~S with the cursor at ~D in ~D columns as ~S"
      (query cursor width expected)
    (cl-weave:expect (%help-search-row query cursor width)
                     :to-equal expected)))
