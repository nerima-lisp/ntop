(in-package #:ntop.ui)

(defstruct
    (table-column
     (:constructor %make-table-column
                   (id header
                       width-kind
                       width
                       max-percent
                       hidden-p
                       sortable-p
                       value-function)))
  id
  header
  width-kind
  width
  max-percent
  hidden-p
  sortable-p
  value-function)

(defun make-table-column (&key id
                               header
                               (width-kind :soft)
                               width
                               max-percent
                               hidden-p
                               sortable-p
                               value-function)
  (check-type header string)
  (unless (member width-kind '(:hard :soft :follow-header))
    (error "Unknown table column width kind ~S." width-kind))
  (when width
    (unless (and (integerp width) (not (minusp width)))
      (error "A table column width must be a non-negative integer or NIL.")))
  (when (and (eq width-kind :hard) (null width))
    (error "A hard table column requires a width."))
  (when (and (member width-kind '(:hard :follow-header)) max-percent)
    (error "A ~S table column cannot have a percentage limit." width-kind))
  (when (and (eq width-kind :follow-header) width)
    (error "A FollowHeader table column cannot set a width."))
  (when max-percent
    (unless (and (numberp max-percent) (<= 0 max-percent 1))
      (error "A soft width limit must be between zero and one.")))
  (when (and value-function (not (functionp value-function)))
    (error "A table column value function must be a function or NIL."))
  (%make-table-column id
                      header
                      width-kind
                      width
                      max-percent
                      (not (null hidden-p))
                      (not (null sortable-p))
                      value-function))

(defmacro define-table-columns (name &body definitions)
  "Define NAME as a list of declarative table columns."
  `(defparameter ,name
     (list
      ,@(mapcar
         (lambda (definition)
           (unless (and (listp definition) (>= (length definition) 3))
             (error "A table column definition needs an ID, header and width kind."))
           (destructuring-bind (id header width-kind &rest options) definition
             `(make-table-column :id
                                 ,id
                                 :header
                                 ,header
                                 :width-kind
                                 ,width-kind
                                 ,@options)))
         definitions))))

(defstruct table-column-layout
  id
  x
  width)

(defconstant +first-cluster-code+ #x100000)
(defconstant +last-cluster-code+ #x10FFFD)
(defconstant +cluster-length-limit+ 32
  "How many characters of one cluster are kept, so hostile text cannot grow a cell.")

(defparameter *glyph-spacer-char* (code-char #xFFFF)
  "The noncharacter in every column of a glyph after its first.")

(defvar *cluster-characters* (make-hash-table :test #'equal)
  "The private-use character that stands for each cluster shown so far.")

(defvar *clusters* (make-array 0 :adjustable t :fill-pointer 0)
  "The (TEXT . WIDTH) of each cluster, in the order of their characters.")

(defun %interned-cluster (character)
  (let ((index (- (char-code character) +first-cluster-code+)))
    (when (< index (length *clusters*))
      (aref *clusters* index))))

(declaim (inline %display-cluster display-cluster-text display-cluster-width))
(defun %display-cluster (character)
  (and (>= (char-code character) +first-cluster-code+)
       (%interned-cluster character)))

(defun display-cluster-text (character)
  "Return the text a terminal needs for CHARACTER, or NIL when it is itself."
  (car (%display-cluster character)))

(defun display-cluster-width (character)
  "Return how many columns the cluster of CHARACTER covers, or NIL without one."
  (cdr (%display-cluster character)))

(defun %zero-width-mark-p (character)
  (and (char>= character (code-char #x300))
       (zerop (cl-tty-kit:char-width character))))

(defun %emoji-sequence-p (cluster)
  "Return true when CLUSTER is one emoji with its marks, skin tones and joined emoji."
  (flet ((pictograph-p (character)
           (sb-unicode:proplist-p character :extended-pictographic)))
    (and (or (find (char cluster 0) "#*0123456789")
             (pictograph-p (char cluster 0)))
         (loop for index from 1 below (length cluster)
               for character = (char cluster index)
               always (or (%zero-width-mark-p character)
                          (pictograph-p character)
                          (char<= (code-char #x1F3FB) character
                                  (code-char #x1F3FF)))))))

(defun %cluster-width (cluster)
  "Return the columns of CLUSTER: an emoji sequence is one glyph, letters add up."
  (cond
    ((not (%emoji-sequence-p cluster)) (cl-tty-kit:string-width cluster))
    ((find (code-char #xFE0F) cluster) 2)
    (t (cl-tty-kit:grapheme-width cluster))))

(defun %intern-cluster (cluster width)
  "Return the character that stands for CLUSTER, or NIL when none is left."
  (or (gethash cluster *cluster-characters*)
      (let ((code (+ +first-cluster-code+ (length *clusters*))))
        (when (<= code +last-cluster-code+)
          (vector-push-extend (cons cluster width) *clusters*)
          (setf (gethash cluster *cluster-characters*) (code-char code))))))

(defun %write-display-cluster (cluster output)
  (let* ((cluster (subseq cluster 0 (min (length cluster) +cluster-length-limit+)))
         (width (%cluster-width cluster))
         (character (and (plusp width) (%intern-cluster cluster width))))
    (cond
      (character
       (write-char character output)
       (loop repeat (1- width) do (write-char *glyph-spacer-char* output)))
      ((plusp width)
       (write-string (remove-if #'%zero-width-mark-p cluster) output)))))

(defun compose-display-text (text)
  "Return TEXT with one character for each terminal column a base and its marks need.
Unicode has a single character for some of them. Any other cluster becomes a
private-use character, followed by a spacer for each further column, and
DISPLAY-CLUSTER-TEXT gives its text back. A mark without a base is left out."
  (check-type text string)
  (flet ((cluster-code-p (character)
           (<= +first-cluster-code+ (char-code character) +last-cluster-code+)))
    (if (some (lambda (character)
                (or (%zero-width-mark-p character) (cluster-code-p character)))
              text)
        (with-output-to-string (output)
          (dolist (grapheme (cl-tty-kit:string-graphemes
                             (sb-unicode:normalize-string text :nfc)))
            (let ((cluster (subseq grapheme
                                   (or (position-if-not #'%zero-width-mark-p grapheme)
                                       (length grapheme)))))
              (if (or (some #'%zero-width-mark-p cluster)
                      (some #'cluster-code-p cluster))
                  (%write-display-cluster cluster output)
                  (write-string cluster output)))))
        text)))

(defun %terminal-text (text)
  "Return TEXT with the text of every cluster in place of its character."
  (if (some #'%display-cluster text)
      (with-output-to-string (output)
        (loop for character across text
              for cluster = (display-cluster-text character)
              do (cond
                   (cluster (write-string cluster output))
                   ((char/= character *glyph-spacer-char*)
                    (write-char character output)))))
      text))

(defun measure-table-text (text)
  (check-type text string)
  (length (sb-ext:string-to-octets (%terminal-text text) :external-format :utf-8)))

(defun truncate-table-text (text width)
  (check-type text string)
  (check-type width (integer 0 *))
  (let ((end (loop with used = 0
                   for character across text
                   for end from 0
                   do (incf used (cl-tty-kit:char-width character))
                   when (> used width)
                     return end
                   finally (return (length text)))))
    ;; A cluster that does not fit whole is left out like a wide character.
    (loop while (and (< 0 end (length text))
                     (char= (char text end) *glyph-spacer-char*))
          do (decf end))
    (subseq text 0 end)))

(defun table-column-cell-text (column row)
  (let ((value
         (if (table-column-value-function column)
             (funcall (table-column-value-function column) row)
             (getf row (table-column-id column)))))
    (typecase value
      (null "")
      (string (compose-display-text value))
      (t (princ-to-string value)))))

(defun table-column-header-width (column)
  (+ (measure-table-text (table-column-header column))
     (if (table-column-sortable-p column)
         1
         0)))

(defun table-column-desired-width (column rows)
  (case (table-column-width-kind column)
    (:hard (table-column-width column))
    (:follow-header (table-column-header-width column))
    (otherwise
     (loop with desired = (table-column-header-width column)
           for row in rows
           for width = (measure-table-text (table-column-cell-text column row))
           when (> width desired)
             do (setf desired width)
           finally (return (max desired (or (table-column-width column) 0)))))))

(defun table-column-initial-width (column rows total-width remaining-width)
  (case (table-column-width-kind column)
    (:hard (table-column-width column))
    (:follow-header (table-column-header-width column))
    (otherwise
     (let* ((desired (table-column-desired-width column rows))
            (header-width (table-column-header-width column))
            (percentage-limit (table-column-max-percent column)))
       (when (> header-width remaining-width)
         (return-from table-column-initial-width nil))
       (let ((soft-limit
               (if percentage-limit
                   (max header-width (ceiling (* percentage-limit total-width)))
                   desired)))
         (min soft-limit desired remaining-width))))))

(defun compute-table-layout (columns total-width &key right-to-left-p rows)
  (check-type total-width (integer 0 *))
  (let* ((column-list (coerce columns 'list))
         (row-list (coerce rows 'list))
         (ordered
          (if right-to-left-p
              (reverse column-list)
              column-list))
         (accepted nil)
         (remaining-width total-width))
    (when (> (length column-list) 100)
      (error "A table cannot contain more than 100 columns."))
    (dolist (column ordered)
      (unless (table-column-hidden-p column)
        (let ((width
               (table-column-initial-width column row-list total-width remaining-width)))
          (when (or (null width) (zerop width) (> width remaining-width))
            (return))
          (push (cons column width) accepted)
          (setf remaining-width (max 0 (- remaining-width width 1))))))
    (setf accepted (nreverse accepted))
    (when right-to-left-p
      ;; BTM returns RTL widths, then DataTable zips them with the original columns.
      (setf accepted
            (loop for column in column-list
                  for entry in (nreverse accepted)
                  collect (cons column (cdr entry)))))
    (when accepted
      (let* ((count (length accepted))
             (per-column (floor remaining-width count))
             (leading-extra (mod remaining-width count)))
        (loop for entry in accepted
              for index from 0
              do (incf (cdr entry)
                       (+ per-column
                          (if (< index leading-extra)
                              1
                              0))))))
    (loop with x = 0
          for (column . width) in accepted
          collect (make-table-column-layout :id
                                            (table-column-id column)
                                            :x
                                            x
                                            :width
                                            width)
          do (incf x (1+ width)))))

(defun cpu-legend-region (total-width &key left-p)
  (check-type total-width (integer 0 *))
  (let ((legend-width (floor (* total-width 3) 20)))
    (if (< legend-width 6)
        (values 0 0 0 total-width)
        (if left-p
            (values 0 legend-width legend-width (- total-width legend-width))
            (values (- total-width legend-width)
                    legend-width
                    0
                    (- total-width legend-width))))))

(defun cpu-legend-label (kind width)
  (check-type width (integer 1 *))
  (cond
    ((eq kind :all) "All")
    ((eq kind :average) "AVG")
    ((and (integerp kind) (not (minusp kind)))
     (if (< width 5)
         (write-to-string kind)
         (format nil "CPU~D" kind)))
    (t (error "Unknown CPU legend entry ~S." kind))))
