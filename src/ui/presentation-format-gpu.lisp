(in-package #:ntop.ui)

(defstruct (gpu-reading
            (:constructor make-gpu-reading
                (&key label usage-percent memory-used-bytes
                      memory-capacity-bytes style))
            (:copier nil))
  (label "GPU" :type string :read-only t)
  (usage-percent nil :type (or null real) :read-only t)
  (memory-used-bytes nil :type (or null (integer 0 *)) :read-only t)
  (memory-capacity-bytes nil :type (or null (integer 0 *)) :read-only t)
  (style nil :read-only t))

(defun gpu-reading-available-p (reading)
  (not (null (or (gpu-reading-usage-percent reading)
                 (gpu-reading-memory-used-bytes reading)))))

(defun %gpu-usage-integer (reading)
  (format-rounded-value (gpu-reading-usage-percent reading) :half-up))

(defun %format-gpu-memory-used (used-bytes)
  (multiple-value-bind (number prefix)
      (format-scaled-value used-bytes
                           :byte
                           :binary-prefixes
                           (format-rule-value :memory-legend :quantity-precision))
    (format nil "~A~AB" number prefix)))

(defun %join-text (separator texts)
  (with-output-to-string (output)
    (loop for (text . more-p) on texts
          do (write-string text output)
             (when more-p (write-string separator output)))))

(defun format-gpu-legend (reading)
  (when (gpu-reading-available-p reading)
    (let ((used (gpu-reading-memory-used-bytes reading))
          (capacity (gpu-reading-memory-capacity-bytes reading)))
      (format nil
              "~A: ~A"
              (gpu-reading-label reading)
              (%join-text
               " "
               (remove nil
                       (list (when (gpu-reading-usage-percent reading)
                               (format nil "~2D% use" (%gpu-usage-integer reading)))
                             (when used
                               (if (and capacity (plusp capacity))
                                   (format-memory-fraction used capacity)
                                   (%format-gpu-memory-used used))))))))))

(defun %format-gpu-title-entry (reading memory-p)
  (let ((usage (gpu-reading-usage-percent reading))
        (used (gpu-reading-memory-used-bytes reading)))
    (%join-text
     " "
     (remove nil
             (list (gpu-reading-label reading)
                   (when usage (format nil "~D%" (%gpu-usage-integer reading)))
                   (when (and used (or memory-p (null usage)))
                     (%format-gpu-memory-used used)))))))

(defun format-gpu-title (readings width)
  "Return the most detailed GPU summary that fits WIDTH columns, or NIL."
  (let ((available (remove-if-not #'gpu-reading-available-p readings)))
    (flet ((candidate (count memory-p)
             (let ((text (%join-text
                          "  "
                          (loop for reading in available
                                repeat count
                                collect (%format-gpu-title-entry reading memory-p)))))
               (when (<= (length text) width) text))))
      (when available
        (or (candidate (length available) t)
            (loop for count from (length available) downto 1
                  thereis (candidate count nil)))))))
