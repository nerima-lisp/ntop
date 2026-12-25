(in-package #:ntop.ui)

(defconstant +first-cluster-code+ #x100000)
(defconstant +cluster-capacity+ (- #x10FFFE +first-cluster-code+))
(defconstant +cluster-length-limit+ 32
  "How many characters of one cluster are kept, so hostile text cannot grow a cell.")

(defparameter *glyph-spacer-char* (code-char #xFFFF)
  "The noncharacter in every column of a glyph after its first.")

(defvar *cluster-characters* (make-hash-table :test #'equal)
  "The private-use character that stands for each cluster of this generation.")

(defvar *clusters* (make-array 0 :adjustable t :fill-pointer 0)
  "The (TEXT . WIDTH) of each cluster, in the order of their characters.")

(defvar *cluster-generation* 0)

(defun reserve-clusters (count)
  "Make room for COUNT more clusters, or half of all, and return the generation.
A new generation gives the characters new meanings, so a cell of one generation
must never be compared with a cell of another."
  (check-type count (integer 0 *))
  (when (< (- +cluster-capacity+ (length *clusters*))
           (min count (floor +cluster-capacity+ 2)))
    (setf (fill-pointer *clusters*) 0)
    (clrhash *cluster-characters*)
    (incf *cluster-generation*))
  *cluster-generation*)

(declaim (inline %display-cluster display-cluster-text display-cluster-width))
(defun %display-cluster (character)
  (let ((index (- (char-code character) +first-cluster-code+)))
    (and (<= 0 index)
         (< index (length *clusters*))
         (aref *clusters* index))))

(defun display-cluster-text (character)
  "Return the text a terminal needs for the CHARACTER of a cell, or NIL when it is itself."
  (car (%display-cluster character)))

(defun display-cluster-width (character)
  "Return how many columns the cluster of CHARACTER covers, or NIL without one."
  (cdr (%display-cluster character)))

(declaim (inline %kana-or-ideograph-p %plain-character-p))
(defun %kana-or-ideograph-p (character)
  "Return true for a character of two columns that no mark is among."
  (let ((code (char-code character)))
    (or (<= #x3041 code #x3096) (<= #x30A0 code #x30FF) (<= #x4E00 code #x9FFF))))

(defun %plain-character-p (character)
  "Return true for a character of the blocks without marks and control characters."
  (let ((code (char-code character)))
    (or (<= #x20 code #x7E) (<= #xA0 code #x2FF) (<= #x2100 code #x262F)
        (<= #x2690 code #x2BFF)
        (%kana-or-ideograph-p character))))

(defmacro %every-character-p ((character text) form)
  "Return true when FORM holds for each CHARACTER of TEXT, fast for the usual strings."
  (flet ((every-form (type)
           `(loop for ,character across (the ,type ,text) always ,form)))
    `(typecase ,text
       ((simple-array character (*)) ,(every-form '(simple-array character (*))))
       (simple-base-string ,(every-form 'simple-base-string))
       (t ,(every-form 'string)))))

(defun %plain-text-p (text)
  (%every-character-p (character text) (%plain-character-p character)))

(defun %separate-characters-p (text)
  "Return true when each character of TEXT is a cluster of one or two columns."
  (%every-character-p (character text)
    (let ((code (char-code character)))
      (or (<= #x20 code #x7E) (<= #xA0 code #x2FF)
          (%kana-or-ideograph-p character)))))

(defun %control-character-p (character)
  (let ((code (char-code character)))
    (or (< code #x20) (<= #x7F code #x9F))))

(defun %zero-width-mark-p (character)
  (and (>= (char-code character) #x300)
       (zerop (cl-tty-kit:char-width character))))

(defparameter *wide-symbol-ranges*
  '((#x17A4 . #x17A4) (#x2630 . #x2637) (#x268A . #x268F) (#x2FFC . #x2FFF)
    (#x4DC0 . #x4DFF) (#x16FF2 . #x16FF6) (#x187F8 . #x187FF) (#x18CFF . #x18CFF)
    (#x18D09 . #x18D1E) (#x18D80 . #x18DF2) (#x1D300 . #x1D356) (#x1D360 . #x1D376)
    (#x1F6D8 . #x1F6D8) (#x1FA89 . #x1FA8A) (#x1FA8E . #x1FA8F) (#x1FABE . #x1FABE)
    (#x1FAC6 . #x1FAC6) (#x1FAC8 . #x1FAC8) (#x1FACD . #x1FACD) (#x1FADC . #x1FADC)
    (#x1FADF . #x1FADF) (#x1FAE9 . #x1FAEA) (#x1FAEF . #x1FAEF))
  "The characters of two columns in unicode-width 0.2.2, which btm uses, and of one in
CL-TTY-KIT, in ascending order.")

(defun %wide-symbol-p (character)
  (loop with code = (char-code character)
        for (start . end) in *wide-symbol-ranges*
        while (<= start code)
          thereis (<= code end)))

(defun character-width (character)
  "Return how many columns CHARACTER takes on its own."
  (if (%wide-symbol-p character) 2 (cl-tty-kit:char-width character)))

(defun %reserved-character-p (character)
  "Return true for a character with a meaning of its own in a cell."
  (or (char= character *glyph-spacer-char*)
      (< -1 (- (char-code character) +first-cluster-code+) +cluster-capacity+)))

(defun %ordinary-character-p (character)
  "Return true when CHARACTER can go into a cell as it is."
  (or (%plain-character-p character)
      (not (or (%control-character-p character)
               (%zero-width-mark-p character)
               (%wide-symbol-p character)
               (%reserved-character-p character)))))

(defun %pictograph-p (character)
  (sb-unicode:proplist-p character :extended-pictographic))

(defun skin-tone-p (character)
  "Return true for a skin tone, which a terminal merges into the emoji before it."
  (char<= (code-char #x1F3FB) character (code-char #x1F3FF)))

(defun %takes-skin-tone-p (character)
  (sb-unicode:proplist-p character :emoji-modifier-base))

(defun %toned-emoji-p (text start end)
  "Return true when TEXT from START to END is an emoji and its skin tone, nothing more."
  (and (= 2 (- end start))
       (skin-tone-p (char text (1+ start)))
       (%takes-skin-tone-p (char text start))))

(defun %separate-skin-tone-p (cluster index)
  "Return true for a skin tone at INDEX that the character before it does not take."
  (and (plusp index)
       (skin-tone-p (char cluster index))
       (let ((previous (char cluster (1- index))))
         (not (or (%takes-skin-tone-p previous)
                  (char= previous (code-char #x200D)))))))

(defun %written-as-is-p (text start end)
  "Return true when the cluster of TEXT from START to END needs no other characters."
  (and (loop for index from start below end
             always (%ordinary-character-p (char text index)))
       (not (%toned-emoji-p text start end))))

(defun %emoji-sequence-p (cluster)
  "Return true when CLUSTER is one emoji with its marks, skin tones and joined emoji."
  (and (or (find (char cluster 0) "#*0123456789")
           (%pictograph-p (char cluster 0)))
       (loop for index from 1 below (length cluster)
             for character = (char cluster index)
             always (or (%zero-width-mark-p character)
                        (%pictograph-p character)
                        (skin-tone-p character)))))

(defun %emoji-sequence-width (cluster)
  "Return the columns of CLUSTER: one glyph, and each skin tone that is not part of it."
  (loop for character across cluster
        for index from 0
        for width = (character-width character)
        if (%separate-skin-tone-p cluster index)
          sum width into separate
        else
          maximize width into glyph
        finally (return (+ separate
                           (if (find (code-char #xFE0F) cluster) 2 glyph)))))

(defun %cluster-width (cluster)
  "Return the columns of CLUSTER: an emoji sequence is one glyph, letters add up."
  (if (%emoji-sequence-p cluster)
      (%emoji-sequence-width cluster)
      (loop for character across cluster sum (character-width character))))

(defun %cluster-display (text start end)
  "Return what a terminal gets for the cluster of TEXT from START to END, and its columns.
Unicode has a single character for some clusters. Marks without a base are left
out, and so is a joiner that the length limit separates from its partner."
  (let ((start (or (position-if-not #'%zero-width-mark-p text :start start :end end)
                   end)))
    (if (or (= start end) (%control-character-p (char text start)))
        (values "" 0)
        (let* ((limit (+ start +cluster-length-limit+))
               (kept (if (> end limit)
                         (string-right-trim (list (code-char #x200D))
                                            (subseq text start limit))
                         (subseq text start end)))
               (cluster (if (= (length kept) 1)
                            kept
                            (sb-unicode:normalize-string kept :nfc))))
          (values cluster (%cluster-width cluster))))))

(defun %intern-cluster (cluster width)
  "Return the character that stands for CLUSTER, or NIL when none is left."
  (or (gethash cluster *cluster-characters*)
      (let ((index (length *clusters*)))
        (when (< index +cluster-capacity+)
          (vector-push-extend (cons cluster width) *clusters*)
          (setf (gethash cluster *cluster-characters*)
                (code-char (+ +first-cluster-code+ index)))))))

(defun %write-base (base width output)
  "Write BASE to OUTPUT, and blanks up to WIDTH columns."
  (write-char base output)
  (loop repeat (- width (cl-tty-kit:char-width base))
        do (write-char #\Space output)))

(defun %write-cluster (cluster width output)
  "Write to OUTPUT the WIDTH cells of CLUSTER.
Without a character left to stand for it, only its base is shown."
  (let ((character (%intern-cluster cluster width))
        (base (char cluster 0)))
    (cond
      (character
       (write-char character output)
       (loop repeat (1- width) do (write-char *glyph-spacer-char* output)))
      (t (%write-base (if (%ordinary-character-p base) base (code-char #xFFFD))
                      width output)))))

(defun %cell-text (text)
  "Return TEXT as the characters of its cells.
A cluster that is no single character becomes a private-use character, followed
by a spacer for each further column. So does a character that means something
else in a cell, whoever wrote it. An emoji loses a skin tone that is all it has."
  (if (or (%plain-text-p text)
          (every (lambda (character)
                   (and (%ordinary-character-p character)
                        (not (skin-tone-p character))))
                 text))
      text
      (with-output-to-string (output)
        (cl-tty-kit:do-grapheme-boundaries (start end text)
          (if (%written-as-is-p text start end)
              (write-string text output :start start :end end)
              (multiple-value-bind (cluster width) (%cluster-display text start end)
                (cond
                  ((zerop width))
                  ((%toned-emoji-p text start end)
                   (%write-base (char text start) width output))
                  ((and (= (length cluster) 1)
                        (%ordinary-character-p (char cluster 0)))
                   (write-string cluster output))
                  (t (%write-cluster cluster width output)))))))))

(defun write-text (screen x y text &key style)
  "Write TEXT into the cells of SCREEN from X, Y. All text must reach a screen here.
Only the text that is written takes up clusters, so cut it to its width first."
  (check-type text string)
  (cl-tty-kit:screen-write-string screen x y (%cell-text text) :style style))

(deftype %text-size ()
  "A number of characters or columns of one text."
  `(integer 0 ,array-dimension-limit))

(defun %visible-end (text width)
  "Return the end of the longest start of TEXT within WIDTH columns, and its columns.
WIDTH is NIL for all of TEXT. Nothing after the first text that does not fit is
composed."
  (let ((limit (or width (1- array-dimension-limit)))
        (used 0)
        (visible-end 0))
    (declare (type %text-size limit used visible-end))
    (flet ((take (end columns)
             (declare (type %text-size end columns))
             (when (> (+ used columns) limit)
               (return-from %visible-end (values visible-end used)))
             (incf used columns)
             (setf visible-end end)))
      (declare (inline take))
      (if (%separate-characters-p text)
          (loop for character across (the string text)
                for end of-type %text-size from 1
                do (take end (if (%kana-or-ideograph-p character) 2 1)))
          (cl-tty-kit:do-grapheme-boundaries (start end text)
            (take end
                  (if (%written-as-is-p text start end)
                      (cl-tty-kit:string-width text :start start :end end)
                      (nth-value 1 (%cluster-display text start end)))))))
    (values visible-end used)))

(defun chart-text-width (text)
  "Return how many columns WRITE-TEXT fills with TEXT."
  (nth-value 1 (%visible-end text nil)))

(defun %cluster-base (text start width)
  "Return the base of the cluster of TEXT at START, and the end of the cluster.
The base is empty when it does not fit WIDTH columns."
  (cl-tty-kit:do-grapheme-boundaries (cluster-start cluster-end text)
    (when (= cluster-start start)
      (let ((base (char (%cluster-display text start cluster-end) 0)))
        (return-from %cluster-base
          (values (if (<= (character-width base) width) (string base) "")
                  cluster-end)))))
  (values "" (length text)))

(defun truncate-table-text (text width &key base-p)
  "Return the start of TEXT that fits WIDTH columns, and where the rest of TEXT starts.
No cluster is cut, but with BASE-P the base of the first one stands for it when
it is wider than WIDTH."
  (check-type text string)
  (check-type width (integer 0 *))
  (multiple-value-bind (end used) (%visible-end text width)
    (if (and base-p (zerop used) (< end (length text)))
        (%cluster-base text end width)
        (values (subseq text 0 end) end))))

(defun chart-truncate-text (text width &key base-p)
  "Return TEXT, or as much of it as fits WIDTH columns with an ellipsis.
BASE-P is that of TRUNCATE-TABLE-TEXT."
  (check-type width (integer 0 *))
  (cond
    ((= (%visible-end text width) (length text)) text)
    ((zerop width) "")
    (t (concatenate 'string (truncate-table-text text (1- width) :base-p base-p)
                    "…"))))

(defun measure-table-text (text)
  "Return the length of TEXT in UTF-8, which btm takes for the width of a column."
  (check-type text string)
  (let ((size 0))
    (declare (type fixnum size))
    (%every-character-p (character text)
      (let ((code (char-code character)))
        (incf size (cond ((< code #x80) 1) ((< code #x800) 2) ((< code #x10000) 3) (t 4)))))
    size))
