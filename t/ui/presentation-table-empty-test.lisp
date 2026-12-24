(in-package #:ntop.test)

(cl-weave:describe "Empty table message"
  (cl-weave:it-each ((t "No d ") (nil "No da"))
      "leaves the scroll bar column free when the table has one: ~S"
      (scroll-bar-p expected)
    (let ((screen (cl-tty-kit:make-screen 5 2)))
      (ntop.ui:draw-table
       screen
       (ntop.ui:make-rectangle :x 0 :y 0 :width 5 :height 2)
       (ntop.ui:make-table-state)
       (ntop.ui:make-table-config
        :columns (list (ntop.ui:make-table-column :id :name :header "Name"))
        :scroll-bar-p scroll-bar-p
        :empty-message "No data")
       '())
      (cl-weave:expect (cl-tty-kit:screen-row-string screen 0)
                       :to-equal expected))))
