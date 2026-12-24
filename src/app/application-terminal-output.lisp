(in-package #:ntop.app.application)

(defparameter *wide-spacer-char* (code-char #xFFFF)
  "The noncharacter that marks the right half of a wide character for a renderer.")

(defun %skin-tone-p (character)
  "Return true for a skin tone, which a terminal merges into the emoji before it."
  (char<= (code-char #x1F3FB) character (code-char #x1F3FF)))

(defun %flag-letter-p (character)
  "Return true for a flag letter, two of which a terminal merges into one glyph."
  (char<= (code-char #x1F1E6) character (code-char #x1F1FF)))

(defun %copy-to-terminal-screen (screen target)
  "Copy SCREEN to TARGET, marking the right half of every wide character.
The mark differs from a blank, so a diff rewrites both halves or neither.
A wide character without its right half, a skin tone, and an unpaired flag letter
become blanks. Return the place, letters and styles of every flag."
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
                        (wide-p (= 2 (cl-tty-kit:char-width character)))
                        (whole-p (and next
                                      wide-p
                                      (not (%skin-tone-p character))
                                      (char= #\Space (cl-tty-kit:cell-char next)))))
                   (cond
                     (flag-p
                      (push (list x y character (cl-tty-kit:cell-style cell)
                                  (cl-tty-kit:cell-char next) (cl-tty-kit:cell-style next))
                            flags))
                     (whole-p
                      (cl-tty-kit:screen-put-cell
                       target (1+ x) y *wide-spacer-char*
                       :style (cl-tty-kit:cell-style cell)))
                     ((or wide-p
                          (%flag-letter-p character)
                          (char= character *wide-spacer-char*))
                      (cl-tty-kit:screen-put-cell
                       target x y #\Space :style (cl-tty-kit:cell-style cell))))
                   (incf x (if (or flag-p whole-p) 2 1))))))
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
A zero-width character owns a cell but moves no cursor, so a blank replaces it.
The right half of a wide character is already covered, so nothing is written."
  (loop for previous = #\Nul then character
        for character across diff
        do (cond
             ((and (char= character #\Newline) (char/= previous #\Return))
              (write-char #\Return output)
              (write-char character output))
             ((char= character *wide-spacer-char*))
             ((%zero-width-graphic-char-p character)
              (write-char #\Space output))
             (t (write-char character output)))))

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
