(in-package #:ntop.app.application)

(defun %skin-tone-p (character)
  "Return true for a skin tone, which a terminal merges into the emoji before it."
  (char<= (code-char #x1F3FB) character (code-char #x1F3FF)))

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
        (loop with x = 0
              while (< x width)
              do (let* ((cell (cl-tty-kit:screen-cell screen x y))
                        (character (cl-tty-kit:cell-char cell))
                        (next (and (< (1+ x) width)
                                   (cl-tty-kit:screen-cell screen (1+ x) y)))
                        (flag-p (and next
                                     (%flag-letter-p character)
                                     (%flag-letter-p (cl-tty-kit:cell-char next))))
                        (cluster-p (char>= character (code-char #x100000)))
                        (cluster-width
                         (and cluster-p (%whole-cluster-width screen x y character)))
                        (wide-p (= 2 (cl-tty-kit:char-width character)))
                        (whole-p (and next
                                      wide-p
                                      (not (%skin-tone-p character))
                                      (char= #\Space (cl-tty-kit:cell-char next)))))
                   (cond
                     (cluster-width
                      (loop for column from (1+ x) below (+ x cluster-width)
                            do (cl-tty-kit:screen-put-cell
                                target column y ntop.ui:*glyph-spacer-char*
                                :style (cl-tty-kit:cell-style cell))))
                     (flag-p
                      (push (list x y character (cl-tty-kit:cell-style cell)
                                  (cl-tty-kit:cell-char next) (cl-tty-kit:cell-style next))
                            flags))
                     (whole-p
                      (cl-tty-kit:screen-put-cell
                       target (1+ x) y ntop.ui:*glyph-spacer-char*
                       :style (cl-tty-kit:cell-style cell)))
                     ((or wide-p
                          (and cluster-p (ntop.ui:display-cluster-width character))
                          (%flag-letter-p character)
                          (char= character ntop.ui:*glyph-spacer-char*))
                      (cl-tty-kit:screen-put-cell
                       target x y #\Space :style (cl-tty-kit:cell-style cell))))
                   (incf x (or cluster-width (if (or flag-p whole-p) 2 1)))))))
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

(defun %zero-width-graphic-char-p (character)
  (and (char> character (code-char #x9F))
       (zerop (cl-tty-kit:char-width character))))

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
             (cluster
              (write-string cluster output)
              (setf covered (1- (ntop.ui:display-cluster-width character))))
             ((char= character ntop.ui:*glyph-spacer-char*)
              (if (plusp covered)
                  (decf covered)
                  (format output "~C[1C" #\Escape)))
             ((and (char= character #\Newline) (char/= previous #\Return))
              (write-char #\Return output)
              (write-char character output))
             ((%zero-width-graphic-char-p character)
              (write-char #\Space output))
             (t
              (write-char character output)
              (setf covered
                    (if (char< character (code-char #x1100))
                        0
                        (1- (cl-tty-kit:char-width character))))))))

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
