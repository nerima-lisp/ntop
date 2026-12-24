(in-package #:ntop.test)

(cl-weave:describe "Display text clusters"
  (cl-weave:it-each
      (((#x78 #x302 #x71 #x302 #x7A) ((#x78 #x302) (#x71 #x302) #x7A))
       ((#xE01 #xE49 #xE32 #xE19) ((#xE01 #xE49) #xE32 #xE19))
       ((#x5E9 #x5C1 #x5DC) ((#x5E9 #x5C1) #x5DC))
       ((#x65 #x301 #x302) ((#xE9 #x302)))
       ((#x61 #x200D #x62) ((#x61 #x200D) #x62))
       ((#x20 #x301 #x61) ((#x20 #x301) #x61))
       ((#x3055 #x309A #x61) ((#x3055 #x309A) :spacer #x61))
       ((#x924 #x94D #x924 #x947) ((#x924 #x94D #x924 #x947) :spacer))
       ((#x2764 #xFE0F #x7A) ((#x2764 #xFE0F) :spacer #x7A))
       ((#x65 #xFE0F) ((#x65 #xFE0F)))
       ((#x1F469 #x200D #x1F4BB) ((#x1F469 #x200D #x1F4BB) :spacer))
       ((#x1F600 #x3099 #x94D #x924)
        ((#x1F600 #x3099 #x94D #x924) :spacer :spacer))
       ((#x10FFFD #x61) ((#x10FFFD) #x61))
       ((#x301 #x61) (#x61))
       ((#x3099 #x94D #x924 #x61) (#x924 #x61))
       ((#x61 #x200B #x62) (#x61 #x62)))
      "gives a cluster without a single character its own columns"
      (codes expected)
    (cl-weave:expect
     (loop for character across (ntop.ui:compose-display-text
                                 (map 'string #'code-char codes))
           for cluster = (ntop.ui:display-cluster-text character)
           collect (cond
                     (cluster (map 'list #'char-code cluster))
                     ((char= character ntop.ui:*glyph-spacer-char*)
                      :spacer)
                     (t (char-code character))))
     :to-equal expected))
  (cl-weave:it "keeps the UTF-8 length of a cluster"
    (let ((text (format nil "a~C~Cb" (code-char #x3055)
                        (code-char #x309A))))
      (cl-weave:expect
       (ntop.ui:measure-table-text (ntop.ui:compose-display-text text))
       :to-be (ntop.ui:measure-table-text text))))
  (cl-weave:it-each ((1 1) (2 1) (3 3) (4 4))
      "cuts a two-column cluster whole at width ~D"
      (width length)
    (cl-weave:expect
     (length (ntop.ui:truncate-table-text
              (ntop.ui:compose-display-text
               (format nil "a~C~Cb" (code-char #x3055)
                       (code-char #x309A)))
              width))
     :to-be length))
  (cl-weave:it "limits the marks and the number of clusters it keeps"
    (let ((ntop.ui::*clusters*
            (make-array 0 :adjustable t :fill-pointer 0))
          (ntop.ui::*cluster-characters*
            (make-hash-table :test #'equal))
          (marks (make-string 100 :initial-element (code-char #x302))))
      (cl-weave:expect
       (length (ntop.ui:display-cluster-text
                (char (ntop.ui:compose-display-text
                       (concatenate 'string "x" marks))
                      0)))
       :to-be 32)
      (loop repeat #xFFFD
            do (vector-push-extend (cons "" 1) ntop.ui::*clusters*))
      (cl-weave:expect
       (ntop.ui:compose-display-text
        (format nil "q~C!" (code-char #x302)))
       :to-equal "q!"))))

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
