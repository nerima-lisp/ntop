(in-package #:ntop.test)

(defun %table-session-row-text (session widget index)
  (let ((rectangle
          (ntop.ui:clickable-area-rectangle
           (find index (%table-session-areas-in session widget :select-row)
                 :key #'ntop.ui:clickable-area-value))))
    (subseq (cl-tty-kit:screen-row-string (%table-session-screen session)
                                          (ntop.ui:rectangle-y rectangle))
            (ntop.ui:rectangle-x rectangle)
            (+ (ntop.ui:rectangle-x rectangle)
               (ntop.ui:rectangle-width rectangle)))))

(defun %table-session-sorted-p (session widget header first-row)
  (and (%table-session-find-text session widget header)
       (search first-row (%table-session-row-text session widget 0))
       t))

(cl-weave:describe "Table column sort"
  (cl-weave:it-each
      ((:disks "Disk(d)▲" "disk00") (:temperature "Sensor(s)▲" "sensor00"))
      "starts ~A in its original order"
      (widget header first-row)
    (cl-weave:expect
     (%table-session-sorted-p (%open-table-session widget) widget header first-row)
     :to-be t))
  (cl-weave:it-each
      (("d" "Disk(d)▼" "disk39") ("m" "Mount(m)▲" "disk00")
       ("u" "Used(u)▼" "disk39") ("n" "Free(n)▼" "disk00")
       ("t" "Total(t)▼" "disk39") ("p" "Used%(p)▼" "disk39")
       ("r" "R/s(r)▼" "disk00") ("w" "W/s(w)▼" "disk00"))
      "sorts Disks with ~A as ~A"
      (key header first-row)
    (let ((session (%open-table-session :disks :columns 260)))
      (%table-session-press session key)
      (cl-weave:expect
       (%table-session-sorted-p session :disks header first-row) :to-be t)))
  (cl-weave:it-each
      (("s" "Sensor(s)▼" "sensor39") ("t" "Temp(t)▼" "sensor39"))
      "sorts Temperatures with ~A as ~A"
      (key header first-row)
    (let ((session (%open-table-session :temperature)))
      (%table-session-press session key)
      (cl-weave:expect
       (%table-session-sorted-p session :temperature header first-row)
       :to-be t)))
  (cl-weave:it-each
      ((:disks "t" "Total(t)▲" "disk00") (:temperature "t" "Temp(t)▲" "sensor00"))
      "reverses ~A when ~A is pressed again"
      (widget key header first-row)
    (let ((session (%open-table-session widget)))
      (%table-session-press session key key)
      (cl-weave:expect
       (%table-session-sorted-p session widget header first-row) :to-be t)))
  (cl-weave:it-each
      ((:disks :total "Total(t)▼" "disk39" "Total(t)▲" "disk00")
       (:temperature :temperature "Temp(t)▼" "sensor39" "Temp(t)▲" "sensor00")
       (:process :memory "Mem%(m)▼" "proc39" "Mem%(m)▲" "proc00"))
      "focuses and sorts ~A when its ~A header is clicked"
      (widget column header first-row reversed-header reversed-first-row)
    (let ((session (%open-table-session :memory)))
      (%table-session-click session widget :sort-column column)
      (cl-weave:expect (%table-session-focus-id session)
                       :to-equal (list widget widget))
      (%table-session-press session "Home")
      (cl-weave:expect
       (%table-session-sorted-p session widget header first-row) :to-be t)
      (%table-session-click session widget :sort-column column)
      (%table-session-press session "Home")
      (cl-weave:expect
       (%table-session-sorted-p session widget reversed-header reversed-first-row)
       :to-be t)))
  (cl-weave:it-each
      ((:disks :used "Used(u)▼" "disk39")
       (:temperature :temperature "Temp(t)▼" "sensor39"))
      "sorts the basic ~A when its ~A header is clicked"
      (widget column header first-row)
    (let ((session (%open-table-session widget :basic-p t)))
      (%table-session-click session widget :sort-column column)
      (cl-weave:expect
       (%table-session-sorted-p session widget header first-row) :to-be t)))
  (cl-weave:it-each
      ((:disks "Total(t)▼" "disk41") (:temperature "Temp(t)▼" "sensor41"))
      "keeps the sort and row number of ~A after an update"
      (widget header first-row)
    (let ((session (%open-table-session widget)))
      (%table-session-press session "j" "j" "t")
      (cl-weave:expect (%table-session-index session widget) :to-equal 2)
      (%table-session-collect session 42)
      (cl-weave:expect (%table-session-index session widget) :to-equal 2)
      (cl-weave:expect
       (%table-session-sorted-p session widget header first-row) :to-be t)))
  (cl-weave:it-each
      ((("m") "Mem%(m)▼" "proc39" "proc41")
       (("n" "n") "Name(n)▼" "proc39" "proc41"))
      "keeps the Processes sort chosen with ~S after an update"
      (keys header first-row updated-first-row)
    (let ((session (%open-table-session :process)))
      (apply #'%table-session-press session keys)
      (%table-session-press session "Home")
      (cl-weave:expect
       (%table-session-sorted-p session :process header first-row) :to-be t)
      (%table-session-collect session 42)
      (cl-weave:expect
       (%table-session-sorted-p session :process header updated-first-row)
       :to-be t)))
  (cl-weave:it "follows the selected process when its header sorts the table"
    (let ((session (%open-table-session :process)))
      (%table-session-press session "j" "j")
      (cl-weave:expect
       (not (null (search "proc02" (%table-session-row-text session :process 2))))
       :to-be t)
      (%table-session-click session :process :sort-column :name)
      (%table-session-click session :process :sort-column :name)
      (cl-weave:expect (%table-session-index session :process) :to-equal 37)
      (cl-weave:expect
       (not (null (search "proc02"
                          (%table-session-row-text session :process 37))))
       :to-be t)))
  (cl-weave:it "sorts only the focused table by key"
    (let ((session (%open-table-session :cpu)))
      (%table-session-press session "t" "s" "d")
      (%table-session-focus session :temperature)
      (%table-session-press session "t")
      (cl-weave:expect
       (%table-session-sorted-p session :disks "Disk(d)▲" "disk00") :to-be t)
      (cl-weave:expect
       (%table-session-sorted-p session :temperature "Temp(t)▼" "sensor39")
       :to-be t)))
  (cl-weave:it "gives every sortable process column a sort order"
    (dolist (column ntop.process.presentation::*process-table-column-prototypes*)
      (when (ntop.ui:table-column-sortable-p column)
        (cl-weave:expect
         (not (null (assoc (ntop.ui:table-column-id column)
                           ntop.process.domain::+process-sort-default-orders+)))
         :to-be t)))))
