(in-package #:ntop.process.presentation)

(deftype cursor-direction () '(member :left :right))

(defstruct
    (process-search-field-state
     (:constructor %make-process-search-field-state))
  (cursor-index 0 :type unsigned-byte)
  (cursor-direction :right :type cursor-direction)
  (view-start 0 :type unsigned-byte)
  (view-width 0 :type unsigned-byte)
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

(defun %move-process-search-cursor (state query cursor)
  "Put the cursor of STATE on the first cluster boundary of QUERY from CURSOR on."
  (let ((previous (process-search-field-state-cursor-index state))
        (next (if (plusp cursor)
                  (ntop.ui:next-text-cursor query (1- cursor))
                  0)))
    (setf (process-search-field-state-cursor-index state) next)
    (cond ((< next previous)
           (setf (process-search-field-state-cursor-direction state) :left))
          ((> next previous)
           (setf (process-search-field-state-cursor-direction state) :right)))
    state))

(defun %process-search-replace-query (state query cursor)
  (setf
    (ntop.process.application:process-search-state-query
     (process-search-field-state-application-state state))
    query)
  (%move-process-search-cursor state query cursor)
  (%compile-process-search-field-state state))

(defun %process-search-edit (query cursor previous next action value)
  "Return the query and the cursor after the edit ACTION, or NIL when nothing is edited.
PREVIOUS and NEXT are the cluster boundaries around CURSOR."
  (flet ((without (start end)
           (values (concatenate 'string (subseq query 0 start) (subseq query end))
                   start)))
    (case action
      ((:insert-text :insert-paste) (%process-search-insert query cursor value))
      (:backspace (when (plusp cursor) (without previous cursor)))
      (:delete-forward (when (< cursor (length query)) (without cursor next)))
      (:delete-previous-word
       (let ((start (ntop.ui:previous-word-cursor query cursor)))
         (unless (= start cursor) (without start cursor))))
      (:clear (values "" 0)))))

(defun %process-search-moved-cursor (query cursor previous next action value)
  (case action
    ((:backspace :delete-forward :delete-previous-word) cursor)
    (:move-left previous)
    (:move-right next)
    (:move-word-left (ntop.ui:previous-word-cursor query cursor))
    (:move-word-right (ntop.ui:next-word-cursor query cursor))
    (:move-home 0)
    (:move-end (length query))
    (:set-cursor
     (check-type value (integer 0 *))
     (min (length query) value))
    (otherwise (error "Unknown process search field action ~S." action))))

(defun %process-search-toggle-option (state action)
  "Toggle the option ACTION names, and return true when it names one."
  (macrolet ((toggle (place) `(progn (setf ,place (not ,place)) t)))
    (case action
      (:toggle-case-sensitive
       (toggle (process-search-field-state-case-sensitive-p state)))
      (:toggle-whole-word
       (toggle (process-search-field-state-whole-word-p state)))
      (:toggle-regex
       (toggle (process-search-field-state-regex-p state))))))

(defun transition-process-search-field (state action &optional value)
  (check-type state process-search-field-state)
  (let* ((query (%process-search-query state))
         (cursor (process-search-field-state-cursor-index state))
         (previous (ntop.ui:previous-text-cursor query cursor))
         (next (ntop.ui:next-text-cursor query cursor)))
    (multiple-value-bind (next-query next-cursor)
        (%process-search-edit query cursor previous next action value)
      (cond
        (next-query (%process-search-replace-query state next-query next-cursor))
        ((%process-search-toggle-option state action)
         (%process-search-replace-query state query cursor))
        ((member action '(:focus :blur))
         (setf (process-search-field-state-focused-p state) (eq action :focus))
         (%move-process-search-cursor state query cursor))
        (t
         (%move-process-search-cursor
          state query
          (%process-search-moved-cursor query cursor previous next action value)))))
    state))
