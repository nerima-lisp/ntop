(in-package #:ntop.cli)

(defun %flag-records ()
  (remove-if-not
   (lambda (entry)
     (eq (ntop.app.domain:parity-entry-kind entry) :flag))
   (ntop.app.domain:btm-parity-catalog)))

(defparameter *largest-btm-integer* (1- (expt 2 64)))

(defun %bare-option-name (name)
  (string-left-trim "-" name))

(defun %option-aliases (entry)
  (let* ((snake (ntop.app.domain:parity-flag-snake-case entry))
         (kebab (ntop.app.domain:parity-flag-kebab-case entry)))
    (remove-duplicates
     (append
      (unless (string= snake kebab)
        (list kebab))
      (mapcar #'%bare-option-name (ntop.app.domain:parity-flag-aliases entry)))
     :test
     #'string-equal)))

(defun %option-short-name (entry)
  (let ((short (ntop.app.domain:parity-flag-short entry)))
    (when (and short (plusp (length short)))
      (%bare-option-name short))))

(defun %option-choices (entry)
  (when (string= (ntop.app.domain:parity-flag-value-type entry) "enum")
    (ntop.app.domain:parity-flag-values entry)))

(defun %make-cli-option (entry)
  (let* ((type (ntop.app.domain:parity-flag-value-type entry))
         (boolean-p (string= type "boolean"))
         (option-type
          (cond
            ((string= type "integer") :integer)
            ((string= type "boolean") nil)
            (t :string)))
         (choices (%option-choices entry))
         (arguments
          (append
           (list :name
                 (ntop.app.domain:parity-flag-snake-case entry)
                 :short
                 (%option-short-name entry)
                 :aliases
                 (%option-aliases entry)
                 :kind
                 (if boolean-p
                     :flag
                     :value))
           (when option-type
             (list :type option-type))
           (when (eq option-type :integer)
             (list :max *largest-btm-integer*))
           (when choices
             (list :choices choices)))))
    (apply #'cl-cli:make-option arguments)))

(defun %make-cli-app ()
  (cl-cli:make-app :name
                   "ntop"
                   :version
                   "0.1.0"
                   :global-options
                   (loop for entry in (%flag-records)
                         unless (string= (ntop.app.domain:parity-flag-value-type entry)
                                         "control")
                           collect (%make-cli-option entry))))

(defun %entry-kind (entry)
  "Return :UNKNOWN, :CONTROL, :FLAG, :INTEGER, or :VALUE."
  (if entry
      (let ((type (ntop.app.domain:parity-flag-value-type entry)))
        (cond
          ((string= type "control") :control)
          ((string= type "boolean") :flag)
          ((string= type "integer") :integer)
          (t :value)))
      :unknown))

(defun %long-option-kind (name)
  (%entry-kind
   (find-if (lambda (entry)
              (or (string= name (ntop.app.domain:parity-flag-snake-case entry))
                  (member name (%option-aliases entry) :test #'string=)))
            (%flag-records))))

(defun %short-option-kind (character)
  (%entry-kind
   (find (string character) (%flag-records) :key #'%option-short-name :test #'equal)))

(defun %split-short-cluster (token)
  "Return the tokens for TOKEN and the kind of the option that ends it."
  (loop for index from 1 below (length token)
        for kind = (%short-option-kind (char token index))
        for end = (1+ index)
        do (case kind
             (:flag)
             (:control (return (values (list (subseq token 0 end)) :control)))
             (:unknown (return (values (list token) :unknown)))
             (t (return
                  (cond
                    ((= end (length token)) (values (list token) kind))
                    ((char= #\= (char token end))
                     (values (list (subseq token 0 end) (subseq token (1+ end))) :flag))
                    (t (values (list token) :flag))))))
        finally (return (values (list token) :flag))))

(defun %check-long-option-case (token)
  "Signal an unknown option when the name in TOKEN has an upper-case letter."
  (let ((name (subseq token 0 (position #\= token))))
    (when (some #'upper-case-p name)
      (error 'cl-cli:cli-unknown-option
             :message (format nil "Unknown option: ~A" name)
             :option (subseq name 2)))))

(defun %split-option-token (token)
  (cond
    ((or (< (length token) 2) (char/= #\- (char token 0)))
     (values (list token) :unknown))
    ((char/= #\- (char token 1)) (%split-short-cluster token))
    ((%check-long-option-case token))
    ((find #\= token) (values (list token) :flag))
    (t (values (list token) (%long-option-kind (subseq token 2))))))

(defun %hyphen-value-p (value)
  (and (< 1 (length value)) (char= #\- (char value 0))))

(defun %btm-arguments (arguments)
  "Rewrite ARGUMENTS so that cl-cli reads them the way btm does.

-r=250 becomes -r 250, nothing after the first help or version option is kept, and an
option followed by another option loses its value, which cl-cli reports as missing."
  (let ((result '()))
    (loop
      (when (or (null arguments) (string= (first arguments) "--"))
        (return))
      (multiple-value-bind (tokens kind) (%split-option-token (pop arguments))
        (setf result (revappend tokens result))
        (cond
          ((or (eq kind :control)
               (and (eq kind :value)
                    arguments
                    (%hyphen-value-p (first arguments))))
           (setf arguments nil))
          ((and arguments (member kind '(:value :integer)))
           (push (pop arguments) result)))))
    (append (nreverse result) arguments)))
