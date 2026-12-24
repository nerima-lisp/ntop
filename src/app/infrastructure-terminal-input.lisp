(in-package #:ntop.app.infrastructure)

(defconstant +terminal-read-size+ 1024)

(defun %incomplete-utf-8-length (octets)
  "Return how many final bytes of OCTETS begin a character without finishing it."
  (loop for length from 1 to (min 3 (length octets))
        for octet = (aref octets (- (length octets) length))
        unless (= (logand octet #xC0) #x80)
          do (return (if (< length
                            (cond ((>= octet #xF0) 4)
                                  ((>= octet #xE0) 3)
                                  ((>= octet #xC0) 2)
                                  (t 1)))
                         length
                         0))
        finally (return 0)))

(defun %paste-open-p (text open-p)
  "Return whether a bracketed paste is open after TEXT, given OPEN-P before it."
  (let ((opened (search (format nil "~C[200~~" #\Escape) text :from-end t))
        (closed (search (format nil "~C[201~~" #\Escape) text :from-end t)))
    (if (or opened closed)
        (> (or opened -1) (or closed -1))
        open-p)))

(defun %undecodable-key-p (event)
  (and (typep event 'cl-tty-kit:key-event)
       (eql (cl-tty-kit:key-event-code event) (code-char #xFFFD))))

(defun %crossterm-key-event (event)
  "Return EVENT as crossterm reports it: ESC ESC is one Escape without Alt."
  (if (and (typep event 'cl-tty-kit:key-event)
           (eql (cl-tty-kit:key-event-code event) #\Esc)
           (equal (cl-tty-kit:key-event-modifiers event) '(:alt)))
      (cl-tty-kit:make-key-event :type :special :code :escape)
      event))

(defun %make-terminal-input-poller (next-chunk)
  "Return a poller that decodes every octet vector NEXT-CHUNK has ready.
NEXT-CHUNK returns the bytes of one terminal read, or NIL when none is waiting.
An ESC that ends a read is the Escape key unless a paste is open or the read
filled its buffer. A paste may have any length."
  (let ((decoder (cl-tty-kit:make-input-decoder
                  :collect-bracketed-paste t
                  :max-pending most-positive-fixnum))
        (incomplete (vector))
        (recent "")
        (paste-open-p nil))
    (flet ((decode (chunk)
             (let* ((octets (concatenate '(simple-array (unsigned-byte 8) (*))
                                         incomplete chunk))
                    (end (- (length octets) (%incomplete-utf-8-length octets)))
                    (text (sb-ext:octets-to-string
                           octets
                           :end end
                           :external-format
                           (list :utf-8 :replacement (code-char #xFFFD))))
                    (marked (concatenate 'string recent text)))
               (setf incomplete (subseq octets end)
                     recent (subseq marked (max 0 (- (length marked) 5)))
                     paste-open-p (%paste-open-p marked paste-open-p))
               (mapcar #'%crossterm-key-event
                       (delete-if #'%undecodable-key-p
                                  (cl-tty-kit:decode-input-chunk
                                   decoder text
                                   :eof (and (not paste-open-p)
                                             (< (length chunk)
                                                +terminal-read-size+)
                                             (= (aref chunk (1- (length chunk)))
                                                27))))))))
      (lambda (state timeout)
        (declare (ignore state timeout))
        (loop for chunk = (funcall next-chunk)
              while chunk
              nconc (decode chunk))))))

(defun %read-terminal-input (fd channel stop-flag)
  "Send the bytes of each read of FD to CHANNEL until STOP-FLAG or end of input."
  (let ((buffer (make-array +terminal-read-size+
                            :element-type '(unsigned-byte 8))))
    (handler-case
        (loop while (zerop (cl-concurrent-kit:atomic-counter-value stop-flag))
              do (when (cl-tty-kit:fd-wait fd :input 0.05)
                   (let ((count (cl-tty-kit:fd-read-octets fd buffer)))
                     (cond ((null count))
                           ((zerop count) (return))
                           (t (cl-concurrent-kit:send
                               channel (subseq buffer 0 count)))))))
      ((or cl-tty-kit:tty-kit-error cl-concurrent-kit:channel-closed) () nil))))

(defun call-with-terminal-input (function fd)
  "Call FUNCTION with an input poller fed by a thread that reads FD.
Reading apart from drawing keeps keys that arrive during a slow frame in
separate reads."
  (let* ((channel (cl-concurrent-kit:make-channel :buffer-size 1024))
         (stop-flag (cl-concurrent-kit:make-atomic-counter))
         (thread
           (cl-concurrent-kit:make-thread
            (lambda () (%read-terminal-input fd channel stop-flag))
            :name "ntop input")))
    (unwind-protect
         (funcall function
                  (%make-terminal-input-poller
                   (lambda ()
                     (values (cl-concurrent-kit:try-recv channel)))))
      (cl-concurrent-kit:atomic-counter-incf stop-flag)
      (cl-concurrent-kit:close-channel channel)
      (cl-concurrent-kit:join-thread thread))))
