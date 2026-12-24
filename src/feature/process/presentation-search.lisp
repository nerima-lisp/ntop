(in-package #:ntop.process.presentation)

(defstruct
    (process-search-field-state
     (:constructor %make-process-search-field-state))
  (cursor-index 0 :type (integer 0 *))
  (regex-p nil)
  (case-sensitive-p nil)
  (whole-word-p nil)
  (command-p nil)
  (focused-p t)
  (application-state (ntop.process.application:make-process-search-state)))

(defun %process-search-query (state)
  (or
   (ntop.process.application:process-search-state-query
    (process-search-field-state-application-state state))
   ""))

(defun %compile-process-search-field-state (state)
  (let* ((query (%process-search-query state))
         (application-state
          (process-search-field-state-application-state state)))
    (if (string= query "")
        (setf
          (ntop.process.application:process-search-state-query
           application-state)
          query
          (ntop.process.application:process-search-state-predicate
           application-state)
          nil
          (ntop.process.application:process-search-state-syntax-error
           application-state)
          nil)
      (ntop.process.domain:compile-process-search
        query
        (process-search-field-state-regex-p state)
        (process-search-field-state-case-sensitive-p state)
        (process-search-field-state-whole-word-p state)
        (process-search-field-state-command-p state)
        (lambda
          (predicate)
          (setf
            (ntop.process.application:process-search-state-query
             application-state)
            query
            (ntop.process.application:process-search-state-predicate
             application-state)
            predicate
            (ntop.process.application:process-search-state-syntax-error
             application-state)
            nil))
        (lambda
          (syntax-error)
          (setf
            (ntop.process.application:process-search-state-query
             application-state)
            query
            (ntop.process.application:process-search-state-predicate
             application-state)
            nil
            (ntop.process.application:process-search-state-syntax-error
             application-state)
            syntax-error))))
    state))

(defun make-process-search-field-state (&key config application-state)
  (let* ((config
          (or config (ntop.shared.application:make-application-config)))
         (application-state
          (or application-state
              (ntop.process.application:make-process-search-state)))
         (state
          (%make-process-search-field-state
            :cursor-index
            (length
             (or
              (ntop.process.application:process-search-state-query
               application-state)
              ""))
            :regex-p
            (ntop.shared.application:application-config-process-regex-p
             config)
            :case-sensitive-p
            (ntop.shared.application:application-config-process-case-sensitive-p
             config)
            :whole-word-p
            (ntop.shared.application:application-config-process-whole-word-p
             config)
            :command-p
            (ntop.shared.application:application-config-process-show-command-p
             config)
            :focused-p
            t
            :application-state
            application-state)))
    (%compile-process-search-field-state state)))

(defun set-process-search-command (state command-p)
  "Make STATE search command lines when COMMAND-P is true, and names otherwise."
  (setf (process-search-field-state-command-p state) command-p)
  (%compile-process-search-field-state state))

(defun %process-search-insert (query cursor text)
  (check-type text string)
  (values
   (concatenate 'string (subseq query 0 cursor) text (subseq query cursor))
   (+ cursor (length text))))

(defun %process-search-previous-word-start (query cursor)
  (loop
    while
    (and (plusp cursor)
         (find (char query (1- cursor))
               (quote (#\Space #\Tab #\Newline #\Return #\Page))))
    do
    (decf cursor))
  (loop
    while
    (and (plusp cursor)
         (not
          (find (char query (1- cursor))
                (quote (#\Space #\Tab #\Newline #\Return #\Page)))))
    do
    (decf cursor))
  cursor)

(defun %process-search-next-word-end (query cursor)
  (loop
    while
    (and (< cursor (length query))
         (not
          (find (char query cursor)
                (quote (#\Space #\Tab #\Newline #\Return #\Page)))))
    do
    (incf cursor))
  (loop
    while
    (and (< cursor (length query))
         (find (char query cursor)
               (quote (#\Space #\Tab #\Newline #\Return #\Page))))
    do
    (incf cursor))
  cursor)

(defun %process-search-replace-query (state query cursor)
  (setf
    (ntop.process.application:process-search-state-query
     (process-search-field-state-application-state state))
    query
    (process-search-field-state-cursor-index state)
    (min (length query) (max 0 cursor)))
  (%compile-process-search-field-state state))

(defun %process-search-delete (state start end)
  "Delete the query of STATE from START below END and return STATE."
  (when (< start end)
    (let ((query (%process-search-query state)))
      (%process-search-replace-query
       state
       (concatenate 'string (subseq query 0 start) (subseq query end))
       start)))
  state)

(defun %process-search-edit (state action value)
  "Return STATE after ACTION, or NIL when ACTION does not edit the query."
  (let ((query (%process-search-query state))
        (cursor (process-search-field-state-cursor-index state)))
    (case action
      ((:insert-text :insert-paste)
       (multiple-value-bind (next-query next-cursor)
           (%process-search-insert query cursor value)
         (%process-search-replace-query state next-query next-cursor)))
      (:backspace
       (%process-search-delete state (max 0 (1- cursor)) cursor))
      (:delete-forward
       (%process-search-delete state cursor (min (length query) (1+ cursor))))
      (:delete-previous-word
       (%process-search-delete
        state (%process-search-previous-word-start query cursor) cursor))
      (:clear
       (%process-search-replace-query state "" 0)))))

(defun %process-search-move-cursor (state action value)
  "Return STATE after ACTION, or NIL when ACTION does not move the cursor."
  (let* ((query (%process-search-query state))
         (cursor (process-search-field-state-cursor-index state))
         (next-cursor
           (case action
             (:move-left (max 0 (1- cursor)))
             (:move-right (min (length query) (1+ cursor)))
             (:move-word-left (%process-search-previous-word-start query cursor))
             (:move-word-right (%process-search-next-word-end query cursor))
             (:move-home 0)
             (:move-end (length query))
             (:set-cursor
              (check-type value (integer 0 *))
              (min (length query) value)))))
    (when next-cursor
      (setf (process-search-field-state-cursor-index state) next-cursor)
      state)))

(defun %process-search-toggle-option (state action)
  "Return STATE after ACTION, or NIL when ACTION does not toggle an option."
  (case action
    (:toggle-case-sensitive
     (setf (process-search-field-state-case-sensitive-p state)
           (not (process-search-field-state-case-sensitive-p state))))
    (:toggle-whole-word
     (setf (process-search-field-state-whole-word-p state)
           (not (process-search-field-state-whole-word-p state))))
    (:toggle-regex
     (setf (process-search-field-state-regex-p state)
           (not (process-search-field-state-regex-p state))))
    (otherwise (return-from %process-search-toggle-option nil)))
  (%process-search-replace-query
   state
   (%process-search-query state)
   (process-search-field-state-cursor-index state)))

(defun %process-search-set-focus (state action)
  "Return STATE after ACTION, or NIL when ACTION does not change the focus."
  (case action
    (:focus
     (setf (process-search-field-state-focused-p state) t)
     state)
    (:blur
     (setf (process-search-field-state-focused-p state) nil)
     state)))

(defun transition-process-search-field (state action &optional value)
  (check-type state process-search-field-state)
  (or (%process-search-edit state action value)
      (%process-search-move-cursor state action value)
      (%process-search-toggle-option state action)
      (%process-search-set-focus state action)
      (error "Unknown process search field action ~S." action)))
