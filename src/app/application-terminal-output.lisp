(in-package #:ntop.app.application)

(defun %flag-letter-p (character)
  "Return true for a flag letter, two of which a terminal merges into one glyph."
  (char<= (code-char #x1F1E6) character (code-char #x1F1FF)))

(defun %whole-cluster-width (screen x y character)
  "Return the columns the cluster of CHARACTER covers at X, Y, or NIL if it is cut."
  (let* ((width (ntop.ui:display-cluster-width character))
         (end (and width (+ x width))))
    (and end
         (<= end (cl-tty-kit:screen-width screen))
         (loop for column from (1+ x) below end
               always (char= ntop.ui:*glyph-spacer-char*
                             (cl-tty-kit:cell-char
                              (cl-tty-kit:screen-cell screen column y))))
         width)))

(declaim (inline %narrow-char-p))
(defun %narrow-char-p (character)
  "Return true for a character before the first one that is wide or marks a glyph."
  (char< character (code-char #x1100)))

(defun %mark-glyph (screen target x y)
  "Mark in TARGET the columns of the glyph at X, Y of SCREEN, or blank a cut one.
Return how many columns it covers and, for a flag, its place, letters and styles."
  (let* ((cell (cl-tty-kit:screen-cell screen x y))
         (character (cl-tty-kit:cell-char cell))
         (style (cl-tty-kit:cell-style cell))
         (next (and (< (1+ x) (cl-tty-kit:screen-width screen))
                    (cl-tty-kit:screen-cell screen (1+ x) y)))
         (cluster-width (%whole-cluster-width screen x y character))
         (wide-p (= 2 (cl-tty-kit:char-width character))))
    (cond
      (cluster-width
       (loop for column from (1+ x) below (+ x cluster-width)
             do (cl-tty-kit:screen-put-cell
                 target column y ntop.ui:*glyph-spacer-char* :style style))
       (values cluster-width nil))
      ((and next
            (%flag-letter-p character)
            (%flag-letter-p (cl-tty-kit:cell-char next)))
       (values 2 (list x y character style
                       (cl-tty-kit:cell-char next) (cl-tty-kit:cell-style next))))
      ((and next
            wide-p
            (not (ntop.ui:skin-tone-p character))
            (char= #\Space (cl-tty-kit:cell-char next)))
       (cl-tty-kit:screen-put-cell
        target (1+ x) y ntop.ui:*glyph-spacer-char* :style style)
       (values 2 nil))
      (t
       (when (or wide-p
                 (ntop.ui:display-cluster-width character)
                 (%flag-letter-p character)
                 (char= character ntop.ui:*glyph-spacer-char*))
         (cl-tty-kit:screen-put-cell target x y #\Space :style style))
       (values 1 nil)))))

(defun %copy-to-terminal-screen (screen target)
  "Copy SCREEN to TARGET, marking every column of a glyph after its first.
The mark differs from a blank and has the style of the first column, so a diff
never consists of a mark alone, which would move no cursor.
A wide character or a cluster without all its columns, a skin tone, and an
unpaired flag letter become blanks. Return the place, letters and styles of
every flag."
  (let ((width (cl-tty-kit:screen-width screen))
        (flags nil))
    (cl-tty-kit:with-screen-batch (target)
      (cl-tty-kit:screen-blit target screen)
      (dotimes (y (cl-tty-kit:screen-height screen))
        (loop with x of-type fixnum = 0
              while (< x width)
              do (if (%narrow-char-p
                      (cl-tty-kit:cell-char (cl-tty-kit:screen-cell screen x y)))
                     (incf x)
                     (multiple-value-bind (columns flag) (%mark-glyph screen target x y)
                       (declare (type fixnum columns))
                       (when flag
                         (push flag flags))
                       (incf x columns))))))
    flags))

(defun %screen-diff (screen renderer shown-p shown-flags)
  "Return the output that shows SCREEN and the flags in it.
RENDERER remembers SCREEN. SHOWN-P is true when the terminal shows the previous
frame of RENDERER, with SHOWN-FLAGS in it. A full repaint is a clear followed by
every cell. The clear is redundant over a shown frame and would expose a blank
screen, except when the flags change: a letter written over an old flag may erase
its new partner."
  (let* ((flags (%copy-to-terminal-screen
                 screen (cl-tty-kit:renderer-screen renderer)))
         (same-flags-p (equalp flags shown-flags)))
    (unless same-flags-p
      (cl-tty-kit:renderer-invalidate renderer))
    (let ((diff (cl-tty-kit:renderer-render renderer))
          (clear (cl-tty-kit:ansi-clear-screen)))
      (values (if (and shown-p same-flags-p (uiop:string-prefix-p clear diff))
                  (subseq diff (length clear))
                  diff)
              flags))))

(defun %write-wide-cluster (cluster width output)
  "Write CLUSTER and leave the cursor WIDTH columns on, however many the terminal counts.
The blanks under it cover the columns that a terminal with a lower count leaves."
  (let ((restore (cl-tty-kit:ansi-restore-cursor)))
    (write-string (cl-tty-kit:ansi-save-cursor) output)
    (loop repeat width do (write-char #\Space output))
    (write-string restore output)
    (write-string cluster output)
    (write-string restore output)
    (format output "~C[~DC" #\Escape width)))

(defun %write-terminal-diff (diff output)
  "Write DIFF to OUTPUT so that every screen cell covers its own terminal column.
The character of a cluster becomes the text of the cluster.
A zero-width character owns a cell but moves no cursor, so a blank replaces it.
A column that the glyph just written covers needs nothing. When the diff has the
column without its glyph, the terminal shows the glyph already and only the
cursor moves."
  (loop with covered = 0
        for previous = #\Nul then character
        for character across diff
        for cluster = (ntop.ui:display-cluster-text character)
        do (cond
             ((char<= #\Space character #\~)
              (write-char character output)
              (setf covered 0))
             (cluster
              (let ((width (ntop.ui:display-cluster-width character)))
                (if (> width 1)
                    (%write-wide-cluster cluster width output)
                    (write-string cluster output))
                (setf covered (1- width))))
             ((char= character ntop.ui:*glyph-spacer-char*)
              (if (plusp covered)
                  (decf covered)
                  (format output "~C[1C" #\Escape)))
             ((and (char= character #\Newline) (char/= previous #\Return))
              (write-char #\Return output)
              (write-char character output))
             (t
              (let ((columns (if (char< character (code-char #xA0))
                                 1
                                 (cl-tty-kit:char-width character))))
                (write-char (if (zerop columns) #\Space character) output)
                (setf covered (max 0 (1- columns))))))))

(defun %show-composition-screen (composition screen)
  "Bring the terminal from the last frame of COMPOSITION to SCREEN."
  (let* ((shown (application-composition-terminal-renderer composition))
         (renderer (or shown
                       (cl-tty-kit:make-renderer (cl-tty-kit:screen-width screen)
                                                 (cl-tty-kit:screen-height screen)))))
    (multiple-value-bind (diff flags)
        (%screen-diff screen renderer (and shown t)
                      (application-composition-terminal-flags composition))
      (%write-terminal-diff diff *standard-output*)
      (finish-output)
      (setf (application-composition-terminal-renderer composition) renderer
            (application-composition-terminal-flags composition) flags))))
