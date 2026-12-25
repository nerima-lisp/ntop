(in-package #:ntop.test)

(defmacro %with-fresh-clusters (() &body body)
  `(let ((ntop.ui::*clusters* (make-array 0 :adjustable t :fill-pointer 0))
         (ntop.ui::*cluster-characters* (make-hash-table :test #'equal))
         (ntop.ui::*cluster-generation* ntop.ui::*cluster-generation*))
     ,@body))

(defun %use-up-clusters ()
  (loop while (< (length ntop.ui::*clusters*) ntop.ui::+cluster-capacity+)
        do (vector-push-extend (cons "?" 1) ntop.ui::*clusters*)))

(defun %cell-text-columns (text)
  "Return how many cells the cell characters of TEXT take."
  (loop for character across (ntop.ui::%cell-text text)
        sum (if (= 2 (cl-tty-kit:char-width character)) 2 1)))

(cl-weave:describe "Display text clusters"
  (cl-weave:it-each
      (((#x78 #x302 #x71 #x302 #x7A) ((#x78 #x302) (#x71 #x302) #x7A))
       ((#xE01 #xE49 #xE32 #xE19) ((#xE01 #xE49) #xE32 #xE19))
       ((#x5E9 #x5C1 #x5DC) ((#x5E9 #x5C1) #x5DC))
       ((#x65 #x301 #x302) ((#xE9 #x302)))
       ((#x61 #x200D #x62) ((#x61 #x200D) #x62))
       ((#x20 #x301 #x61) ((#x20 #x301) #x61))
       ((#x3055 #x309A #x61) ((#x3055 #x309A) :spacer #x61))
       ((#x304B #x3099 #x61) (#x304C #x61))
       ((#x924 #x94D #x924 #x947) ((#x924 #x94D #x924 #x947) :spacer))
       ((#x2764 #xFE0F #x7A) ((#x2764 #xFE0F) :spacer #x7A))
       ((#x65 #xFE0F) ((#x65 #xFE0F)))
       ((#x1F469 #x200D #x1F4BB) ((#x1F469 #x200D #x1F4BB) :spacer))
       ((#x1F600 #x3099 #x94D #x924)
        ((#x1F600 #x3099 #x94D #x924) :spacer :spacer))
       ((#x1F44D #x1F3FD #x62) (#x1F44D #x62))
       ((#x261D #x1F3FD #x62) (#x261D #x20 #x62))
       ((#x1F600 #x1F3FD #x62) (#x1F600 #x1F3FD #x62))
       ((#x1F600 #x1F3FD #x302 #x62)
        ((#x1F600 #x1F3FD #x302) :spacer :spacer :spacer #x62))
       ((#x10FFFD #x61) ((#x10FFFD) #x61))
       ((#x100000 #x302) ((#x100000 #x302)))
       ((#xFFFF #x61) ((#xFFFF) #x61))
       ((#x301 #x61) (#x61))
       ((#x3099 #x94D #x924 #x61) (#x924 #x61))
       ((#x61 #x200B #x62) (#x61 #x62))
       ((#x61 #x9 #xD #xA #x62) (#x61 #x62)))
      "gives a cluster without a single character its own columns"
      (codes expected)
    (cl-weave:expect
     (loop for character across (ntop.ui::%cell-text (map 'string #'code-char codes))
           for cluster = (ntop.ui:display-cluster-text character)
           collect (cond
                     (cluster (map 'list #'char-code cluster))
                     ((char= character ntop.ui:*glyph-spacer-char*)
                      :spacer)
                     (t (char-code character))))
     :to-equal expected))
  (cl-weave:it-each
      (((#x1F44D #x1F3FD) 2) ((#x261D #x1F3FD) 2)
       ((#x1F600 #x1F3FD) 4) ((#x2764 #x1F3FD) 3)
       ((#x1F44D #x1F3FD #x302) 2) ((#x1F600 #x1F3FD #x302) 4)
       ((#x1F600 #x302 #x1F3FD) 4) ((#x1F600 #x1F3FD #xFE0F) 4)
       ((#x1F44D #xFE0F #x1F3FD) 4) ((#x1F600 #x200D #x1F3FD) 2)
       ((#x1F469 #x1F3FD #x200D #x1F4BB) 2)
       ((#x2630) 2) ((#x2630 #x302) 2) ((#x4DC0) 2) ((#x1FAE9) 2) ((#x2638) 1)
       ((#x1F600 #x1F3FD #x200D #x1F4BB) 4))
      "puts a letter after ~S as many columns on as btm does: ~D"
      (codes columns)
    (let ((text (map 'string #'code-char codes))
          (screen (cl-tty-kit:make-screen 8 1)))
      (ntop.ui:write-text screen 0 0 (format nil "~Ab" text))
      (cl-weave:expect
       (loop for x below 8
             when (char= #\b (cl-tty-kit:cell-char (cl-tty-kit:screen-cell screen x 0)))
               collect x)
       :to-equal (list columns))
      (cl-weave:expect (ntop.ui:chart-text-width text) :to-be columns)))
  (cl-weave:it-each (((#x304B #x3099) 6) ((#x61 #x200B #x62) 5) ((#xE9 #x1F600) 6))
      "measures ~S by its UTF-8 length before any composition"
      (codes length)
    (cl-weave:expect (ntop.ui:measure-table-text (map 'string #'code-char codes))
                     :to-be length))
  (cl-weave:it-each ((0 0) (1 1) (2 1) (3 3) (4 4))
      "cuts a two-column cluster whole at width ~D"
      (width length)
    (cl-weave:expect
     (length (ntop.ui:truncate-table-text
              (format nil "a~C~Cb" (code-char #x3055) (code-char #x309A)) width))
     :to-be length))
  (cl-weave:it-each (((#x1F1EF #x1F1F5) 1) ((#x1F44D #x1F3FD) 1) ((#x915 #x93E) 1))
      "leaves out the cluster ~S that does not fit width ~D"
      (codes width)
    (cl-weave:expect (ntop.ui:truncate-table-text (map 'string #'code-char codes) width)
                     :to-equal ""))
  (cl-weave:it "cuts a two-column cluster whole before an ellipsis too"
    (let ((text (format nil "a~C~Cbc" (code-char #x3055) (code-char #x309A))))
      (cl-weave:expect (ntop.ui:chart-truncate-text text 3) :to-equal "a…")
      (cl-weave:expect (ntop.ui:chart-truncate-text text 4)
                       :to-equal (format nil "~A…" (subseq text 0 3)))
      (cl-weave:expect (ntop.ui:chart-truncate-text text 5) :to-equal text)))
  (cl-weave:it "checks every character of each kind of string"
    (let ((upper-case-p
            (compile nil '(lambda (text)
                           (ntop.ui::%every-character-p (character text)
                             (upper-case-p character))))))
      (flet ((answers (letters)
               (mapcar upper-case-p
                       (list (coerce letters '(simple-array character (*)))
                             (coerce letters 'simple-base-string)
                             (make-array (length letters)
                                         :element-type 'character :adjustable t
                                         :initial-contents letters)))))
        (cl-weave:expect (mapcar #'answers '("" "AB" "aB" "Ab"))
                         :to-equal '((t t t) (t t t) (nil nil nil) (nil nil nil))))))
  (cl-weave:it-each
      ((ntop.ui::%kana-or-ideograph-p
        (#x3040 #x3041 #x3096 #x3099 #x30A0 #x30FF #x4DFF #x4E00 #x9FFF #xA000)
        (#x3041 #x3096 #x30A0 #x30FF #x4E00 #x9FFF))
       (ntop.ui::%plain-character-p
        (#x1F #x20 #x7E #x7F #x9F #xA0 #x2FF #x300 #x20FF #x2100 #x262F #x2630
         #x268F #x2690 #x2BFF #x2C00 #x3099 #x4E00)
        (#x20 #x7E #xA0 #x2FF #x2100 #x262F #x2690 #x2BFF #x4E00))
       (ntop.ui::%wide-symbol-p
        (#x17A3 #x17A4 #x17A5 #x262F #x2630 #x2637 #x2638 #x4DBF #x4DC0 #x4DFF #x4E00
         #x1FAEE #x1FAEF #x1FAF0)
        (#x17A4 #x2630 #x2637 #x4DC0 #x4DFF #x1FAEF)))
      "accepts with ~S, of ~S, only ~S"
      (predicate codes accepted)
    (cl-weave:expect
     (remove-if-not (lambda (code)
                      (funcall (symbol-function predicate) (code-char code)))
                    codes)
     :to-equal accepted))
  (cl-weave:it-each ((ntop.ui:display-cluster-text (nil "さ゚" nil))
                     (ntop.ui:display-cluster-width (nil 2 nil)))
      "finds with ~S the cluster of a character in use only: ~S"
      (reader expected)
    (%with-fresh-clusters ()
      (let ((character (char (ntop.ui::%cell-text "さ゚") 0)))
        (cl-weave:expect
         (loop for candidate in (list #\a character
                                      (code-char (1+ (char-code character))))
               collect (funcall (symbol-function reader) candidate))
         :to-equal expected))))
  (cl-weave:it-each (((#x61 #x93E #x93E #x93E #x62) 3 "…" "a…")
                     ((#x200B #x61 #x93E #x93E #x93E #x62) 3 nil "a…")
                     ((#x61 #x93E #x93E #x93E #x62) 1 "…" "…")
                     ((#x3055 #x309A #x61) 2 "…" "…")
                     ((#x62 #x61 #x93E #x93E #x93E) 3 "b…" "b…"))
      "shows the base of a first cluster of ~S that does not fit width ~D on request"
      (codes width whole base)
    (let ((text (map 'string #'code-char codes)))
      (cl-weave:expect (ntop.ui:chart-truncate-text text width)
                       :to-equal (or whole (format nil "~C…" (char text 0))))
      (cl-weave:expect (ntop.ui:chart-truncate-text text width :base-p t)
                       :to-equal base)))
  (cl-weave:it "continues after the whole cluster when only its base is shown"
    (cl-weave:expect
     (multiple-value-list
      (ntop.ui:truncate-table-text
       (map 'string #'code-char '(#x61 #x93E #x93E #x93E #x62)) 2 :base-p t))
     :to-equal '("a" 4)))
  (cl-weave:it "takes a shortcut only for characters that stand alone"
    (cl-weave:expect
     (loop for code from 0 to #xFFFF
           for character = (code-char code)
           for width = (cl-tty-kit:char-width character)
           when (or (and (ntop.ui::%plain-character-p character) (zerop width))
                    (and (ntop.ui::%separate-characters-p (string character))
                         (or (/= width (ntop.ui:chart-text-width (string character)))
                             (/= 2 (length (cl-tty-kit:string-graphemes
                                            (format nil "~C~C" character character)))))))
             collect code)
     :to-equal '()))
  (cl-weave:it "counts the columns that it writes, for any text"
    (let ((random (sb-ext:seed-random-state 7))
          (codes #(#x61 #x9 #x301 #x302 #x3055 #x309A #x94D #x924 #x200B #x200D #x1F600
                   #x1F3FD #xFE0F #x1F1EF #x1100 #x1161 #x100000 #x10FFFD #xFFFF #x23)))
      (loop repeat 3000
            for text = (map-into (make-string (random 12 random))
                                 (lambda () (code-char (aref codes (random 20 random)))))
            for width = (random 12 random)
            for cut = (ntop.ui:truncate-table-text text width)
            do (unless (and (= (%cell-text-columns text)
                                 (ntop.ui:chart-text-width text))
                              (<= (%cell-text-columns cut) width)
                              (string= cut (subseq text 0 (length cut))))
                   (error "~S is miscounted at width ~D." (map 'list #'char-code text)
                          width)))))
  (cl-weave:it "drops a joiner that the limit separates from its emoji"
    (let* ((man (code-char #x1F468))
           (joined (format nil "~C~v@{~A~:*~}" man 16
                           (format nil "~C~C" (code-char #x200D) man)))
           (cluster (ntop.ui:display-cluster-text
                     (char (ntop.ui::%cell-text joined) 0))))
      (cl-weave:expect (char cluster (1- (length cluster))) :to-be man)))
  (cl-weave:it "limits the marks that it keeps on one base"
    (cl-weave:expect
     (length (ntop.ui:display-cluster-text
              (char (ntop.ui::%cell-text
                     (concatenate 'string "x"
                                  (make-string 100 :initial-element (code-char #x302))))
                    0)))
     :to-be 32)))

(cl-weave:describe "Display text cluster supply"
  (cl-weave:it "takes up clusters for the visible part of a name only"
    (%with-fresh-clusters ()
      (funcall (%name-table-frame
                (with-output-to-string (output)
                  (loop for code from #x4E00 below #x5E00
                        do (format output "~C~C" (code-char code) (code-char #x302)))))
               (cl-tty-kit:make-screen 30 3))
      (cl-weave:expect (<= 1 (length ntop.ui::*clusters*) 15) :to-be t)))
  (cl-weave:it-each (((#x71 #x302 #x21) "q!") ((#x3055 #x309A #x21) "さ!")
                     ((#x100000 #x21) (#xFFFD #x21))
                     ((#x2630 #x21) (#xFFFD #x20 #x21))
                     ((#x924 #x94D #x924 #x21) (#x924 #x20 #x21)))
      "shows only the base of ~S when no cluster is left, and all of it later"
      (codes base)
    (%with-fresh-clusters ()
      (%use-up-clusters)
      (let ((text (map 'string #'code-char codes))
            (generation ntop.ui::*cluster-generation*))
        (cl-weave:expect (ntop.ui::%cell-text text)
                         :to-equal (if (stringp base) base (map 'string #'code-char base)))
        (cl-weave:expect (%cell-text-columns text)
                         :to-be (ntop.ui:chart-text-width text))
        (cl-weave:expect (ntop.ui:reserve-clusters 100) :to-be (1+ generation))
        (cl-weave:expect
         (ntop.ui:display-cluster-text (char (ntop.ui::%cell-text text) 0))
         :to-equal (string-right-trim "!" text)))))
  (cl-weave:it "keeps the generation while enough clusters are left"
    (%with-fresh-clusters ()
      (let ((generation (ntop.ui:reserve-clusters 1000000)))
        (ntop.ui::%cell-text (format nil "q~C" (code-char #x302)))
        (cl-weave:expect (ntop.ui:reserve-clusters 1000000) :to-be generation)
        (cl-weave:expect (length ntop.ui::*clusters*) :to-be 1))))
  (cl-weave:it "repaints a cluster whose character meant another one in the last frame"
    (%with-fresh-clusters ()
      (flet ((draw (base)
               (lambda (screen)
                 (ntop.ui:write-text screen 0 0
                                     (format nil "~C~Cab" base (code-char #x302)))
                 (%use-up-clusters))))
        (cl-weave:expect
         (%last-frame-shows-p (format nil "k~Cab" (code-char #x302)) 12 1
                              (draw #\q) (draw #\k))
         :to-be t))))
  (cl-weave:it "is the only way for text into a cell"
    (cl-weave:expect
     (loop for file in (directory (merge-pathnames
                                   "src/**/*.lisp" (asdf:system-source-directory "ntop")))
           when (search "screen-write-string" (uiop:read-file-string file))
             collect (pathname-name file))
     :to-equal '("presentation-text"))))
