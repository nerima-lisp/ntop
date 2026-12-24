(in-package #:ntop.app.application)

(defparameter *wide-spacer-char* (code-char #xFFFF)
  "The noncharacter that marks the right half of a wide character for a renderer.")

(defun %merging-character-p (character)
  "Return true for a skin tone or a flag letter.
A terminal may merge it with its neighbor into one glyph, which then no longer
matches the cells that a diff addresses."
  (or (char<= (code-char #x1F3FB) character (code-char #x1F3FF))
      (char<= (code-char #x1F1E6) character (code-char #x1F1FF))))

(defun %copy-to-terminal-screen (screen target)
  "Copy SCREEN to TARGET, marking the right half of every wide character.
The mark differs from a blank, so a diff rewrites both halves or neither.
A wide character without its right half and a merging character become blanks."
  (let ((width (cl-tty-kit:screen-width screen)))
    (cl-tty-kit:with-screen-batch (target)
      (cl-tty-kit:screen-blit target screen)
      (dotimes (y (cl-tty-kit:screen-height screen))
        (loop with x = 0
              while (< x width)
              do (let* ((cell (cl-tty-kit:screen-cell screen x y))
                        (character (cl-tty-kit:cell-char cell))
                        (merging-p (%merging-character-p character))
                        (wide-p (= 2 (cl-tty-kit:char-width character)))
                        (whole-p (and wide-p
                                      (not merging-p)
                                      (< (1+ x) width)
                                      (char= #\Space
                                             (cl-tty-kit:cell-char
                                              (cl-tty-kit:screen-cell
                                               screen (1+ x) y))))))
                   (cond
                     (whole-p
                      (cl-tty-kit:screen-put-cell
                       target (1+ x) y *wide-spacer-char*
                       :style (cl-tty-kit:cell-style cell)))
                     ((or wide-p merging-p (char= character *wide-spacer-char*))
                      (cl-tty-kit:screen-put-cell
                       target x y #\Space :style (cl-tty-kit:cell-style cell))))
                   (incf x (if whole-p 2 1))))))))

(defun %screen-diff (screen renderer shown-p)
  "Return the output that shows SCREEN and remember it in RENDERER.
SHOWN-P is true when the terminal shows the previous frame of RENDERER. A full
repaint is a clear followed by every cell, so the clear is redundant over that
frame and would expose a blank screen."
  (%copy-to-terminal-screen screen (cl-tty-kit:renderer-screen renderer))
  (let ((diff (cl-tty-kit:renderer-render renderer))
        (clear (cl-tty-kit:ansi-clear-screen)))
    (if (and shown-p (uiop:string-prefix-p clear diff))
        (subseq diff (length clear))
        diff)))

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
             ((or (char= character *wide-spacer-char*)
                  (and (char= character #\Space)
                       (= 2 (cl-tty-kit:char-width previous)))))
             ((%zero-width-graphic-char-p character)
              (write-char #\Space output))
             (t (write-char character output)))))

(defun %show-composition-screen (composition screen)
  "Bring the terminal from the last frame of COMPOSITION to SCREEN."
  (let* ((shown (application-composition-terminal-renderer composition))
         (renderer (or shown
                       (cl-tty-kit:make-renderer (cl-tty-kit:screen-width screen)
                                                 (cl-tty-kit:screen-height screen)))))
    (%write-terminal-diff (%screen-diff screen renderer (and shown t))
                          *standard-output*)
    (finish-output)
    (setf (application-composition-terminal-renderer composition) renderer)))
