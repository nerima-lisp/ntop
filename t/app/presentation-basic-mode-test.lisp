(in-package #:ntop.test)

(defun %basic-session-row (session row)
  (string-right-trim " " (cl-tty-kit:screen-row-string
                          (%table-session-screen session) row)))

(defun %basic-search-session (&rest keys)
  (apply #'%table-session-press
         (%open-table-session :process :basic-p t :columns 80 :rows 24)
         keys))

(defun %basic-memory-lines (swap-used swap-total)
  (let ((screen (cl-tty-kit:make-screen 40 4))
        (config (ntop.shared.application:make-application-config :basic-p t)))
    (ntop.ui:draw-widget
     :memory screen (ntop.ui:make-rectangle :x 0 :y 0 :width 40 :height 4)
     nil config
     (list :ram-used-bytes 1024 :ram-total-bytes 4096
           :swap-used-bytes swap-used :swap-total-bytes swap-total))
    (loop for row below 4
          for text = (string-trim " " (cl-tty-kit:screen-row-string screen row))
          unless (string= text "")
            collect (subseq text 0 3))))

(cl-weave:describe "Basic mode like btm 0.15.0"
  (cl-weave:it "switches every memory gauge between amounts and percentages with %"
    (let ((session (%open-table-session :process :basic-p t :columns 80 :rows 24)))
      (funcall (ntop.app.application:application-composition-on-snapshot
                (%table-session-composition session))
               (ntop.app.domain:make-collection-snapshot
                :sampled-at 4d0
                :memory-sample
                (ntop.memory.domain:make-memory-sample
                 :sampled-at 4d0
                 :ram-used-bytes 2147483648 :ram-total-bytes 8589934592
                 :swap-used-bytes 1073741824 :swap-total-bytes 2147483648
                 :cache-used-bytes 0 :cache-total-bytes 8589934592)))
      (%table-session-focus session :memory)
      (flet ((gauges ()
               (loop for name in '("RAM" "SWP" "CHE")
                     collect (multiple-value-bind (x y)
                                 (%table-session-find-text session :memory name)
                               (string-trim
                                " │"
                                (subseq (cl-tty-kit:screen-row-string
                                         (%table-session-screen session) y)
                                        x 40)))))
             (ends-with-p (text end)
               (and (>= (length text) (length end))
                    (string= end text :start2 (- (length text) (length end)))))
             (bars (texts)
               (mapcar (lambda (text) (count #\| text)) texts)))
        (let ((amounts (gauges)))
          (cl-weave:expect
           (mapcar #'ends-with-p amounts
                   '("2.0GiB/8.0GiB]" "1.0GiB/2.0GiB]" "0.0GiB/8.0GiB]"))
           :to-equal '(t t t))
          (%table-session-press session "%")
          (cl-weave:expect
           (mapcar #'ends-with-p (gauges) '(" 25%]" " 50%]" "  0%]"))
           :to-equal '(t t t))
          (cl-weave:expect (bars (gauges)) :to-equal (bars amounts))
          (%table-session-press session "%")
          (cl-weave:expect (gauges) :to-equal amounts)))))
  (cl-weave:it-each
      ((:cpu) (:network) (:process))
      "keeps the memory amounts when % is pressed on ~A"
      (widget)
    (let ((session (%open-table-session :process :basic-p t :columns 80 :rows 24)))
      (%table-session-focus session widget)
      (%table-session-press session "%")
      (cl-weave:expect
       (not (null (%table-session-find-text session :memory "GiB/8.0GiB")))
       :to-be t)
      (cl-weave:expect
       (not (null (%table-session-find-text session :process "Mem(m)")))
       :to-be (eq widget :process))))
  (cl-weave:it "shows 0% before the first memory sample"
    (let ((screen (cl-tty-kit:make-screen 40 1)))
      (ntop.ui:draw-widget
       :memory screen (ntop.ui:make-rectangle :x 0 :y 0 :width 40 :height 1)
       nil (ntop.shared.application:make-application-config :basic-p t)
       (list :percent-p t))
      (cl-weave:expect
       (not (null (search "  0%]" (cl-tty-kit:screen-row-string screen 0))))
       :to-be t)))
  (cl-weave:it "draws the swap gauge only when the machine has swap"
    (cl-weave:expect (%basic-memory-lines 0 0) :to-equal '("RAM"))
    (cl-weave:expect (%basic-memory-lines 0 2048) :to-equal '("RAM" "SWP")))
  (cl-weave:it-each
      ((0 0 2) (0 2048 3))
      "counts the gauge rows for swap ~D of ~D"
      (used total expected)
    (cl-weave:expect
     (ntop.app.presentation::%screen-basic-memory-rows
      (ntop.memory.domain:make-memory-sample
       :sampled-at 0d0 :ram-used-bytes 1 :ram-total-bytes 2
       :swap-used-bytes used :swap-total-bytes total
       :cache-used-bytes 1 :cache-total-bytes 2)
      nil)
     :to-equal expected))
  (cl-weave:it "shows the search text and its options between two side lines"
    (let ((session (%basic-search-session "/" "p")))
      (cl-weave:expect (%basic-session-row session 21)
                       :to-equal (format nil "│> p~79T│"))
      (cl-weave:expect (%basic-session-row session 22)
                       :to-equal (format nil "│~79T│"))
      (cl-weave:expect
       (search "│Case" (%basic-session-row session 23)) :to-equal 0)
      (cl-weave:expect
       (char (cl-tty-kit:screen-row-string (%table-session-screen session) 23) 79)
       :to-equal #\│)))
  (cl-weave:it "keeps the table text in place when a panel takes the keys"
    (dolist (key '("/" "s"))
      (let ((session (%basic-search-session key)))
        (multiple-value-bind (x y)
            (%table-session-find-text session :process "proc00")
          (let ((row (cl-tty-kit:screen-row-string
                      (%table-session-screen session) y))
                (left (if (string= key "/") 0 11)))
            (cl-weave:expect (char row left) :to-equal #\Space)
            (cl-weave:expect (char row 79) :to-equal #\Space)
            (%table-session-click session :process :select-row 1)
            (cl-weave:expect
             (multiple-value-list
              (%table-session-find-text session :process "proc00"))
             :to-equal (list x y))
            (cl-weave:expect
             (char (cl-tty-kit:screen-row-string
                    (%table-session-screen session) y)
                   left)
             :to-equal #\│))))))
  (cl-weave:it-each ((t) (nil))
      "highlights the whole selected row of the sort list, basic ~A"
      (basic-p)
    (let* ((session (%table-session-press
                     (%open-table-session :process :basic-p basic-p
                                                   :columns 80 :rows 24)
                     "s"))
           (screen (%table-session-screen session))
           (selected (ntop.ui:presentation-theme-style :default :selected-text)))
      (cl-weave:expect
       (loop for y below 24
             for columns = (loop for x from 0 to 10
                                 when (equal (cl-tty-kit:cell-style
                                              (cl-tty-kit:screen-cell screen x y))
                                             selected)
                                   collect x)
             when columns
               collect columns)
       :to-equal '((1 2 3 4 5 6 7 8 9)))))
  (cl-weave:it "draws the unfocused search text without side lines"
    (let ((session (%basic-search-session "/" "p")))
      (%table-session-click session :process :select-row 1)
      (cl-weave:expect (%basic-session-row session 21) :to-equal " > p"))))

(cl-weave:describe "Widgets that do not fit"
  (cl-weave:it "leaves a one-row widget blank as btm 0.15.0 does"
    (let ((session (%open-table-session :process :columns 20 :rows 6)))
      (cl-weave:expect (%basic-session-row session 2) :to-equal "")
      (cl-weave:expect (char (%basic-session-row session 3) 0) :to-equal #\┌)
      (cl-weave:expect (char (%basic-session-row session 5) 0) :to-equal #\└)))
  (cl-weave:it-each
   ((10 3) (10 2) (30 3))
   "leaves a ~Ax~A screen blank while the search is open as btm 0.15.0 does"
   (columns rows)
   (let ((session (%table-session-press
                   (%open-table-session :process :columns columns :rows rows) "/")))
     (cl-weave:expect
      (loop for row below rows collect (%basic-session-row session row))
      :to-equal (make-list rows :initial-element ""))))
  (cl-weave:it "keeps the search of a two-row process table"
    (let ((session (%table-session-press
                    (%open-table-session :process :columns 20 :rows 6) "/")))
      (cl-weave:expect (char (%basic-session-row session 3) 0) :to-equal #\┌)
      (cl-weave:expect (char (%basic-session-row session 5) 0) :to-equal #\└)))
  (cl-weave:it "keeps the title of a process table that has one row left"
    (let ((session (%table-session-press
                    (%open-table-session :process :columns 40 :rows 12) "/")))
      (cl-weave:expect
       (%basic-session-row session 6)
       :to-equal (format nil "┌ Processes ~27,,,'─A┐" ""))
      (cl-weave:expect (char (%basic-session-row session 7) 0)
                       :to-equal #\┌))))
