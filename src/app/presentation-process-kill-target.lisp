(in-package #:ntop.app.presentation)

(defun %current-process-targets (state config snapshot previous-process-sample)
  "Return the rows, the row of each process, the table configuration, the selected index
and the sample of the process table that STATE asks for."
  (multiple-value-bind (rows matching-rows table-config table-state)
      (%screen-process-rows
       snapshot state config (screen-process-sort-state config state)
       (list :previous-sample previous-process-sample))
    (values rows matching-rows table-config
            (ntop.ui:table-state-selected-index table-state)
            (and snapshot
                 (ntop.app.domain:collection-snapshot-process-sample snapshot)))))

(defun %drawn-process-targets (drawn)
  "Return for the DRAWN table what %CURRENT-PROCESS-TARGETS returns."
  (values (%drawn-process-rows drawn)
          (%drawn-process-matching-rows drawn)
          (%drawn-process-table-config drawn)
          (%drawn-process-selected-index drawn)
          (%drawn-process-sample drawn)))

(defun %shown-process-name (row table-config)
  "Return the command of ROW when the table shows commands, or else its name."
  (if (find :command
            (ntop.process.presentation:process-table-visible-columns table-config)
            :key #'ntop.ui:table-column-id)
      (ntop.process.domain:process-row-command row)
      (ntop.process.domain:process-row-name row)))

(defun resolve-selected-process-targets
    (state config snapshot previous-process-sample)
  "Return the pids and the shown name of the selected row, and the sample it was read from.
The row is the one on the screen, whatever changed since the draw. Only a state that was
never drawn has its rows built here."
  (let ((drawn (screen-drawn-process-rows state)))
    (multiple-value-bind (rows matching-rows table-config selected-index sample)
        (if drawn
            (%drawn-process-targets drawn)
            (%current-process-targets
             state config snapshot previous-process-sample))
      (let ((row (and selected-index
                      (ntop.app.application:process-row-for-selection
                       (nth selected-index rows)))))
        (flet ((key-of (row)
                 (ntop.app.application:process-row-selection-key row table-config)))
          (values
           (cond
             ((null row) nil)
             ((ntop.process.presentation:process-table-config-grouped-p table-config)
              (loop with key = (key-of row)
                    for candidate in matching-rows
                    when (equal (key-of candidate) key)
                      collect (ntop.process.domain:process-row-pid candidate)))
             (t (list (ntop.process.domain:process-row-pid row))))
           (and row (%shown-process-name row table-config))
           sample))))))
