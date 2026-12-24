(in-package #:ntop.app.presentation)

(defun %screen-process-columns-signature (state config snapshot table-config width)
  (let ((display (ntop.app.application:shown-process-display state config)))
    (list width
          (mapcar #'ntop.ui:table-column-id
                  (ntop.process.presentation:process-table-visible-columns table-config))
          (if (ntop.process.domain:process-display-tree display)
              :tree
              (ntop.process.domain:process-display-shape display))
          (ntop.app.domain:app-state-selected-widget state)
          (ntop.app.domain:app-state-expanded-p state)
          (ntop.app.domain:app-state-active-dialog state)
          (ntop.app.application:focused-table state config)
          (ntop.app.application:process-panel-open-p state :process-search)
          (ntop.app.application:process-panel-open-p state :process-sort)
          (and snapshot
               (ntop.app.domain:collection-snapshot-process-sample snapshot)
               t))))

(defun %screen-hold-process-columns (state config snapshot table-config rows width)
  "Return TABLE-CONFIG with column widths that stay until the table is rearranged."
  (let* ((states (ntop.app.domain:app-state-widget-v-states state))
         (signature (%screen-process-columns-signature
                     state config snapshot table-config width))
         (held (gethash :process-column-layout states)))
    (unless (equal (car held) signature)
      (setf held
            (cons signature
                  (ntop.process.presentation:compute-process-table-layout
                   table-config rows width))
            (gethash :process-column-layout states) held))
    (ntop.process.presentation:process-table-config-with-layout
     table-config (cdr held))))
