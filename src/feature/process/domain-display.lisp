(in-package #:ntop.process.domain)

(deftype process-row-shape ()
  "One row per process, one row per name, or a tree with its open branches."
  '(or (member :flat :grouped :grouped-by-tab) process-tree-state))

(defstruct (process-display
            (:constructor %make-process-display
                (shape command-p memory-mode name-share kernel-threads-hidden-p))
            (:copier nil))
  (shape :flat :type process-row-shape :read-only t)
  (command-p nil :type boolean :read-only t)
  (memory-mode :percent :type (member :percent :bytes) :read-only t)
  (name-share 3/10 :type (member 3/10 1/2) :read-only t)
  (kernel-threads-hidden-p nil :type boolean :read-only t))

(defun make-process-display
    (&key tree-p tree-collapsed-p grouped-p command-p bytes-p hide-kernel-threads-p)
  "Return the display the options ask for. Grouping takes precedence over a tree."
  (%make-process-display
   (cond
     (grouped-p :grouped)
     (tree-p (make-process-tree-state :default-collapsed-p tree-collapsed-p))
     (t :flat))
   (and command-p t)
   (if bytes-p :bytes :percent)
   3/10
   (and hide-kernel-threads-p t)))

(defun %process-display-with-shape (display shape)
  (%make-process-display shape
                         (process-display-command-p display)
                         (process-display-memory-mode display)
                         (process-display-name-share display)
                         (process-display-kernel-threads-hidden-p display)))

(defun process-display-tree (display)
  "Return the open branches of the tree in DISPLAY, or NIL when it shows no tree."
  (let ((shape (process-display-shape display)))
    (and (process-tree-state-p shape) shape)))

(defun process-display-grouped-p (display)
  (and (member (process-display-shape display) '(:grouped :grouped-by-tab) :test #'eq)
       t))

(defun process-display-grouped-by-tab-p (display)
  (eq (process-display-shape display) :grouped-by-tab))

(defun process-display-toggle-grouping (display)
  (typecase (process-display-shape display)
    (process-tree-state display)
    ((eql :flat) (%process-display-with-shape display :grouped-by-tab))
    (t (%process-display-with-shape display :flat))))

(defun process-display-toggle-tree (display collapsed-p)
  "Switch DISPLAY between the flat list and a tree whose branches start COLLAPSED-P."
  (typecase (process-display-shape display)
    (process-tree-state (%process-display-with-shape display :flat))
    ((eql :flat)
     (%process-display-with-shape
      display (make-process-tree-state :default-collapsed-p collapsed-p)))
    (t display)))

(defun process-display-change-branch (display pid change)
  (let ((tree (process-display-tree display)))
    (if (and tree pid)
        (%process-display-with-shape
         display
         (ecase change
           (:toggle (process-tree-state-toggle tree pid))
           (:collapse (process-tree-state-set-collapsed tree pid t))
           (:expand (process-tree-state-set-collapsed tree pid nil))))
        display)))

(defun process-display-toggle-command (display)
  (let ((command-p (not (process-display-command-p display))))
    (%make-process-display (process-display-shape display)
                           command-p
                           (process-display-memory-mode display)
                           (if (or command-p (process-display-tree display))
                               1/2
                               3/10)
                           (process-display-kernel-threads-hidden-p display))))

(defun process-display-toggle-memory (display)
  (%make-process-display (process-display-shape display)
                         (process-display-command-p display)
                         (if (eq (process-display-memory-mode display) :bytes)
                             :percent
                             :bytes)
                         (process-display-name-share display)
                         (process-display-kernel-threads-hidden-p display)))

(defun process-display-toggle-kernel-threads (display)
  (%make-process-display (process-display-shape display)
                         (process-display-command-p display)
                         (process-display-memory-mode display)
                         (process-display-name-share display)
                         (not (process-display-kernel-threads-hidden-p display))))

(defun process-display-sort-key (display key)
  "Return the column of DISPLAY that stands where KEY stood, or NIL when it is hidden."
  (case key
    ((:pid :count) (if (process-display-grouped-p display) :count :pid))
    ((:name :command) (if (process-display-command-p display) :command :name))
    ((:user :state) (unless (process-display-grouped-by-tab-p display) key))
    (otherwise key)))

(defun process-display-select-sort-key (display sort-state key)
  "Return SORT-STATE after the user picks KEY in DISPLAY."
  (if (and (eq key :count)
           (process-display-grouped-by-tab-p display)
           (not (eq key (process-sort-state-key sort-state))))
      (make-process-sort-state
       :key key
       :order :descending
       :memory-mode (process-sort-state-memory-mode sort-state))
      (process-sort-select-key sort-state key)))
