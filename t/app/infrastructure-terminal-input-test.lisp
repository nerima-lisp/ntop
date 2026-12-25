(in-package #:ntop.test)

(defun %terminal-octets (control &rest arguments)
  (sb-ext:string-to-octets (apply #'format nil control arguments)
                           :external-format :utf-8))

(defun %decoded-terminal-reads (&rest reads)
  "Return (TYPE CODE MODIFIERS) for each key event of READS."
  (let ((poll (ntop.app.infrastructure::%make-terminal-input-poller
               (lambda () (pop reads)))))
    (mapcar (lambda (event)
              (list (cl-tty-kit:key-event-type event)
                    (cl-tty-kit:key-event-code event)
                    (cl-tty-kit:key-event-modifiers event)))
            (funcall poll nil 0))))

(defun %cat-program ()
  ;; cl-tty-kit passes :environment NIL to SBCL.
  ;; Resolve the program before the child is created.
  (let ((path (sb-ext:posix-getenv "PATH")))
    (unless path
      (error "PATH is unset."))
    (or
     (loop for directory in (uiop:split-string path :separator ":")
           for candidate =
             (uiop:ensure-absolute-pathname
              (merge-pathnames
               "cat"
               (uiop:ensure-directory-pathname
                (if (string= directory "")
                    (uiop:getcwd)
                    directory)))
              (uiop:getcwd))
           when (probe-file candidate)
             return (namestring candidate))
     (error "Executable cat was not found on PATH."))))

(cl-weave:describe "terminal input"
  (cl-weave:it "returns no event when no read is ready"
    (cl-weave:expect (%decoded-terminal-reads) :to-equal nil))

  (cl-weave:it "delivers a paste with line breaks as one event"
    (cl-weave:expect
     (%decoded-terminal-reads
      (%terminal-octets "~C[200~~fsal~Cdd~%q~C[201~~j"
                        #\Escape #\Return #\Escape))
     :to-equal
     (list (list :paste (format nil "fsal~Cdd~%q" #\Return) nil)
           (list :character #\j nil))))

  (cl-weave:it "keeps a paste whole when its end marker is split after ESC"
    (cl-weave:expect
     (%decoded-terminal-reads
      (%terminal-octets "~C[20" #\Escape)
      (%terminal-octets "0~~dd~C" #\Escape)
      (%terminal-octets "[201~~"))
     :to-equal (list (list :paste "dd" nil))))

  (cl-weave:it "takes ESC at the end of a read as the Escape key"
    (cl-weave:expect
     (%decoded-terminal-reads (%terminal-octets "a~C" #\Escape)
                              (%terminal-octets "j"))
     :to-equal
     (list (list :character #\a nil)
           (list :special :escape nil)
           (list :character #\j nil))))

  (cl-weave:it "takes two ESC in one read as one Escape key as crossterm does"
    (cl-weave:expect
     (%decoded-terminal-reads (%terminal-octets "~C~Cj" #\Escape #\Escape)
                              (%terminal-octets "~C~C" #\Escape #\Escape)
                              (%terminal-octets "~C~C~C"
                                                #\Escape #\Escape #\Escape))
     :to-equal
     (list (list :special :escape nil)
           (list :character #\j nil)
           (list :special :escape nil)
           (list :special :escape nil)
           (list :special :escape nil))))

  (cl-weave:it "keeps a paste of five million characters out of the keys"
    (let* ((size 5000000)
           (chunk (make-array 1000 :element-type '(unsigned-byte 8)
                                   :initial-element (char-code #\d)))
           (left (/ size (length chunk)))
           (reads (list (%terminal-octets "~C[200~~" #\Escape)))
           (poll (ntop.app.infrastructure::%make-terminal-input-poller
                  (lambda ()
                    (cond (reads (pop reads))
                          ((plusp left)
                           (when (zerop (decf left))
                             (push (%terminal-octets "~C[201~~j" #\Escape)
                                   reads))
                           chunk)))))
           (events (funcall poll nil 0)))
      (cl-weave:expect (mapcar #'cl-tty-kit:key-event-type events)
                       :to-equal '(:paste :character))
      (cl-weave:expect (length (cl-tty-kit:key-event-code (first events)))
                       :to-be size)))

  (cl-weave:it "takes ESC and a character in one read as an Alt key"
    (cl-weave:expect
     (%decoded-terminal-reads (%terminal-octets "~Cj" #\Escape))
     :to-equal (list (list :character #\j '(:alt)))))

  (cl-weave:it "waits for the rest of a sequence that a full read cuts after ESC"
    (let ((events (%decoded-terminal-reads
                   (%terminal-octets "~A~C"
                                     (make-string 1023 :initial-element #\a)
                                     #\Escape)
                   (%terminal-octets "[A"))))
      (cl-weave:expect (length events) :to-be 1024)
      (cl-weave:expect (first (last events)) :to-equal '(:special :up nil))))

  (cl-weave:it "joins a character split between reads"
    (dolist (character (mapcar #'code-char '(#xB5 #x3042 #x1F600)))
      (let ((octets (%terminal-octets "~C" character)))
        (loop for split from 1 below (length octets)
              do (cl-weave:expect
                  (%decoded-terminal-reads (subseq octets 0 split)
                                           (subseq octets split))
                  :to-equal (list (list :character character nil)))))))

  (cl-weave:it "skips bytes that are not UTF-8 and keeps the keys after them"
    (cl-weave:expect
     (%decoded-terminal-reads
      (coerce '(255 113 128 128 128 128) '(vector (unsigned-byte 8)))
      (%terminal-octets "j"))
     :to-equal '((:character #\q nil) (:character #\j nil))))

  (cl-weave:it "passes mouse reports on between keys"
    (let* ((reads (list (%terminal-octets "a~C[<0;5;7M~C[<64;1;2Mb"
                                          #\Escape #\Escape)))
           (poll (ntop.app.infrastructure::%make-terminal-input-poller
                  (lambda () (pop reads))))
           (events (funcall poll nil 0)))
      (cl-weave:expect (mapcar #'type-of events)
                       :to-equal '(cl-tty-kit:key-event cl-tty-kit:mouse-event
                                   cl-tty-kit:mouse-event cl-tty-kit:key-event))))

  (cl-weave:it "stops its thread when the caller signals an error"
    (multiple-value-bind (input output) (sb-posix:pipe)
      (unwind-protect
           (progn
             (cl-weave:expect
              (handler-case
                  (ntop.app.infrastructure::call-with-terminal-input
                   (lambda (poll) (declare (ignore poll)) (error "stop"))
                   input)
                (simple-error () :signaled))
              :to-be :signaled)
             (cl-weave:expect
              (count "ntop input" (sb-thread:list-all-threads)
                     :key #'sb-thread:thread-name :test #'equal)
              :to-be 0))
        (sb-posix:close output)
        (sb-posix:close input))))

  (cl-weave:it "reads keys from a file descriptor on its own thread"
    (multiple-value-bind (input output) (sb-posix:pipe)
      (unwind-protect
           (let ((stream (sb-sys:make-fd-stream output :output t
                                                       :buffering :none)))
             (cl-weave:expect
              (ntop.app.infrastructure::call-with-terminal-input
               (lambda (poll)
                 (write-char #\q stream)
                 (finish-output stream)
                 (loop repeat 200
                       for events = (funcall poll nil 0)
                       when events
                         return (mapcar #'cl-tty-kit:key-event-code events)
                       do (sleep 0.01)))
               input)
              :to-equal '(#\q)))
        (sb-posix:close output)
        (sb-posix:close input))))

  (cl-weave:it "stops reading at end of input and on a failed descriptor"
    (multiple-value-bind (input output) (sb-posix:pipe)
      (sb-posix:close output)
      (let ((channel (cl-concurrent-kit:make-channel :buffer-size 1))
            (stop-flag (cl-concurrent-kit:make-atomic-counter)))
        (cl-weave:expect
         (ntop.app.infrastructure::%read-terminal-input input channel stop-flag)
         :to-be nil)
        (cl-weave:with-mocked-functions
            (((symbol-function 'cl-tty-kit:fd-read-octets)
              (lambda (fd buffer)
                (declare (ignore fd buffer))
                (cl-concurrent-kit:atomic-counter-incf stop-flag)
                nil)))
          (cl-weave:expect
           (ntop.app.infrastructure::%read-terminal-input
            input channel stop-flag)
           :to-be nil)))
      (sb-posix:close input)))

  (cl-weave:it-each ((2004 #\h #\l) (7 #\l #\h))
      "gives the terminal mode ~D the state ~C for the session and ~C on exit"
      (mode during after)
    (let ((pty (cl-tty-kit:make-pty :program (%cat-program)))
          (output (make-string-output-stream)))
      (unwind-protect
           (progn
             (ntop.app.infrastructure:call-with-terminal-session
              (constantly nil)
              :output-stream output
              :fd (cl-tty-kit:pty-fd pty))
             (let ((text (get-output-stream-string output)))
               (cl-weave:expect
                (< -1
                   (or (search (format nil "~C[?~D~C" #\Escape mode during) text) -1)
                   (or (search (format nil "~C[?~D~C" #\Escape mode after) text) -1))
                :to-be t)))
        (cl-tty-kit:close-pty pty)))))
