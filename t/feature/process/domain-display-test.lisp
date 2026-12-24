(in-package #:ntop.test)

(defun %display-sort-state (key order)
  (ntop.process.domain:make-process-sort-state :key key :order order))

(cl-weave:describe "Process display"
  (cl-weave:it-each
      (((:tree-p t :grouped-p t) nil t)
       ((:tree-p t) t nil)
       ((:grouped-p t) nil t)
       (() nil nil))
      "options ~S start a tree ~A or groups ~A, never both"
      (options tree-p grouped-p)
    (let ((display (apply #'ntop.process.domain:make-process-display options)))
      (cl-weave:expect
       (and (ntop.process.domain:process-display-tree display) t) :to-be tree-p)
      (cl-weave:expect
       (ntop.process.domain:process-display-grouped-p display) :to-be grouped-p)))
  (cl-weave:it "leaves a tree alone when grouping is toggled"
    (let ((display (ntop.process.domain:make-process-display :tree-p t)))
      (cl-weave:expect
       (ntop.process.domain:process-display-toggle-grouping display) :to-be display)))
  (cl-weave:it "leaves groups alone when the tree is toggled"
    (let ((display (ntop.process.domain:make-process-display :grouped-p t)))
      (cl-weave:expect
       (ntop.process.domain:process-display-toggle-tree display nil) :to-be display)))
  (cl-weave:it "returns to the flat list after a second toggle"
    (let ((flat (ntop.process.domain:make-process-display)))
      (dolist (toggle
               (list #'ntop.process.domain:process-display-toggle-grouping
                     (lambda (display)
                       (ntop.process.domain:process-display-toggle-tree display t))))
        (cl-weave:expect
         (ntop.process.domain:process-display-shape
          (funcall toggle (funcall toggle flat)))
         :to-be :flat))))
  (cl-weave:it "returns to the flat list when Tab is pressed on initial groups"
    (cl-weave:expect
     (ntop.process.domain:process-display-shape
      (ntop.process.domain:process-display-toggle-grouping
       (ntop.process.domain:make-process-display :grouped-p t)))
     :to-be :flat))
  (cl-weave:it "changes branches only in a tree and only for a process"
    (let ((flat (ntop.process.domain:make-process-display))
          (tree (ntop.process.domain:make-process-display :tree-p t)))
      (cl-weave:expect
       (ntop.process.domain:process-display-change-branch flat 1 :toggle) :to-be flat)
      (cl-weave:expect
       (ntop.process.domain:process-display-change-branch tree nil :toggle)
       :to-be tree)))
  (cl-weave:it "widens the name column for commands and trees"
    (flet ((share (display)
             (ntop.process.domain:process-display-name-share display))
           (toggle (display)
             (ntop.process.domain:process-display-toggle-command display)))
      (let ((flat (ntop.process.domain:make-process-display))
            (tree (ntop.process.domain:make-process-display :tree-p t)))
        (cl-weave:expect
         (list (share flat) (share (toggle flat)) (share (toggle (toggle flat)))
               (share (toggle (toggle tree))))
         :to-equal '(3/10 1/2 3/10 1/2)))))
  (cl-weave:it-each
      ((:pid :count) (:count :count) (:user nil) (:state nil) (:name :name)
       (:cpu-percent :cpu-percent))
      "sort column ~A becomes ~A once Tab groups the rows"
      (key expected)
    (cl-weave:expect
     (ntop.process.domain:process-display-sort-key
      (ntop.process.domain:process-display-toggle-grouping
       (ntop.process.domain:make-process-display))
      key)
     :to-be expected))
  (cl-weave:it-each
      ((:count :pid) (:pid :pid) (:user :user) (:state :state) (:name :command)
       (:command :command))
      "sort column ~A becomes ~A in a flat list of commands"
      (key expected)
    (cl-weave:expect
     (ntop.process.domain:process-display-sort-key
      (ntop.process.domain:make-process-display :command-p t)
      key)
     :to-be expected))
  (cl-weave:it "sorts a newly picked count from the largest group after Tab"
    (let ((sort-state
            (ntop.process.domain:process-display-select-sort-key
             (ntop.process.domain:process-display-toggle-grouping
              (ntop.process.domain:make-process-display))
             (%display-sort-state :name :ascending)
             :count)))
      (cl-weave:expect
       (list (ntop.process.domain:process-sort-state-key sort-state)
             (ntop.process.domain:process-sort-state-order sort-state))
       :to-equal '(:count :descending)))))
