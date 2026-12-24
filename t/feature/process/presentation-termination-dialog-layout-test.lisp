(in-package #:ntop.test)

(defun %dialog-row-placement (available line-count choice-count)
  (multiple-value-bind (text-rows choice-rows)
      (ntop.process.presentation::%process-dialog-row-heights
       available line-count choice-count)
    (destructuring-bind (text-y choices-y)
        (ntop.process.presentation::%dialog-even-offsets
         available (list text-rows choice-rows))
      (list available text-y text-rows choices-y choice-rows))))

(defun %drawn-signal-dialog (columns rows process-name pids)
  (let* ((sample
           (apply #'%f8b-process-sample
                  (loop for name in '("HUP" "INT" "QUIT" "ILL" "TRAP" "ABRT" "EMT"
                                      "FPE" "KILL" "BUS" "SEGV" "SYS" "PIPE"
                                      "ALRM" "TERM" "URG" "STOP" "TSTP" "CONT"
                                      "CHLD" "TTIN" "TTOU" "IO" "XCPU" "XFSZ"
                                      "VTALRM" "PROF" "WINCH" "INFO" "USR1" "USR2")
                        for number from 1
                        collect (%f8b-process-signal
                                 (format nil "SIG~A" name) number))))
         (config (ntop.shared.application:make-application-config))
         (dialog (%f8b-opened-termination-dialog pids process-name sample config))
         (target (%f8b-kill-target columns rows)))
    (loop for row below rows
          do (ntop.ui:draw-table-text
              target 0 row (make-string columns :initial-element #\x) :normal))
    (%f8b-draw-termination-dialog target columns rows dialog config sample)
    (%f8b-kill-lines target)))

(cl-weave:describe "Kill dialog layout"
  ;; Rows computed by ratatui-core 0.1.2 for the constraints in
  ;; btm 0.15.0 src/canvas/dialogs/process_kill_dialog.rs:
  ;; available rows, message start and height, choice start and height.
  (cl-weave:it-each
      ((1 32
        ((1 0 1 1 0)
         (2 0 1 1 1)
         (5 0 1 1 4)
         (12 0 1 1 11)
         (33 0 1 1 32)
         (34 0 1 2 32)
         (35 1 1 2 32)
         (36 1 1 3 32)
         (38 2 1 4 32)))
       (3 32
        ((1 0 1 1 0)
         (2 0 1 1 1)
         (4 0 2 2 2)
         (5 0 3 3 2)
         (6 0 3 3 3)
         (9 0 3 3 6)
         (34 0 3 3 31)
         (36 0 3 4 32)
         (37 1 3 4 32)))
       (5 32
        ((1 0 1 1 0)
         (4 0 2 2 2)
         (5 0 3 3 2)
         (8 0 4 4 4)
         (9 0 5 5 4)
         (10 0 5 5 5)
         (37 0 5 5 32)
         (38 0 5 6 32)
         (40 1 5 7 32)))
       (1 1
        ((1 0 0 0 1)
         (2 0 1 1 1)
         (3 0 1 2 1)
         (4 1 1 2 1)
         (5 1 1 3 1)
         (6 1 1 4 1)))
       (3 1
        ((1 0 0 0 1)
         (2 0 1 1 1)
         (3 0 2 2 1)
         (4 0 3 3 1)
         (5 0 3 4 1)
         (6 1 3 4 1)
         (7 1 3 5 1)
         (8 1 3 6 1))))
      "places ~D message lines and ~D choice rows like btm 0.15.0"
      (line-count choice-count expected)
    (cl-weave:expect
     (loop for (available) in expected
           collect (%dialog-row-placement available line-count choice-count))
     :to-equal expected))
  (cl-weave:it "keeps the choices visible on a short terminal"
    (cl-weave:expect
     (%drawn-signal-dialog 20 8 "Reinloom" '(1 2 3 4 5 6 7 8))
     :to-equal
     '("┌ Sel Esc to close ┐"
       "│ Kill 8 processes▲│"
       "│   with the name  │"
       "│ 'Reinloom'? Press│"
       "│    13: PIPE     █│"
       "│    14: ALRM      │"
       "│    15: TERM     ▼│"
       "└──────────────────┘")))
  (cl-weave:it "wraps the message on a narrow terminal"
    (cl-weave:expect
     (%drawn-signal-dialog 18 13 "ps" '(1 2 3 4 5 6 7))
     :to-equal
     '("┌ S Esc to close ┐"
       "│Kill 7 processe▲│"
       "│  with the name │"
       "│   'ps'? Press  │"
       "│    ENTER to    │"
       "│    confirm.    │"
       "│   10: BUS     █│"
       "│   11: SEGV     │"
       "│   12: SYS      │"
       "│   13: PIPE     │"
       "│   14: ALRM     │"
       "│   15: TERM    ▼│"
       "└────────────────┘"))))
