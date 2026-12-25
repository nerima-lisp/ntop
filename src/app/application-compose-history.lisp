(in-package #:ntop.app.application)

(defstruct (application-composition (:constructor %make-application-composition))
  config
  (zoom-seconds 60d0)
  (initial-zoom-seconds 60d0)
  (history-window-widths (make-hash-table :test (function eq)))
  (now (function %monotonic-seconds))
  (time-label-timers (make-hash-table :test (function eq)))
  draw-screen
  external-on-action
  process-signal-sender
  (history-stores (make-array 0 :adjustable t :fill-pointer 0))
  (history-index (make-hash-table :test (function equal)))
  (history-names (make-hash-table :test (function equal)))
  (history-keys (make-array 0 :adjustable t :fill-pointer 0))
  (network-samples (make-array 0 :adjustable t :fill-pointer 0))
  (gpu-memory-device-totals (make-hash-table :test (function equal)))
  latest-snapshot
  frozen-snapshot
  frozen-previous-process-sample
  frozen-view
  shown-unix-time
  shown-unavailability-reasons
  previous-disk-sample
  previous-process-sample
  latest-process-sample
  disk-rows
  paused-p
  selection-active-p
  screen
  terminal-renderer
  terminal-flags
  cluster-generation
  screen-columns
  screen-rows
  clickable-areas
  render
  on-snapshot
  on-action
  on-terminal-change)
(defstruct composition-view
  history-keys
  network-samples
  gpu-memory-device-totals
  disk-rows)
(defun %live-composition-view (composition)
  (make-composition-view
   :history-keys (application-composition-history-keys composition)
   :network-samples (application-composition-network-samples composition)
   :gpu-memory-device-totals
   (application-composition-gpu-memory-device-totals composition)
   :disk-rows (application-composition-disk-rows composition)))
(defun %composition-view (composition)
  "Return the collected data to draw, which stands still while paused."
  (or (application-composition-frozen-view composition)
      (%live-composition-view composition)))
(defun %copy-live-composition-view (composition)
  (let* ((view (%live-composition-view composition))
         (totals (make-hash-table :test (function equal))))
    (maphash (lambda (id total) (setf (gethash id totals) total))
             (composition-view-gpu-memory-device-totals view))
    (make-composition-view
     :history-keys (copy-seq (composition-view-history-keys view))
     :network-samples (copy-seq (composition-view-network-samples view))
     :gpu-memory-device-totals totals
     :disk-rows (composition-view-disk-rows view))))
(defun %make-composition-history-store (config)
  (let ((interval
          (/ (ntop.shared.application:application-config-rate-ms config)
             1000d0)))
    (ntop.shared.domain:make-history-store
     1
     :retention-seconds
     (ntop.shared.application:application-config-retention-seconds config)
     :sample-interval-seconds interval
     :initial-window-seconds
     (ntop.shared.application:application-config-time-window-seconds config)
     :zoom-step-seconds
     (ntop.shared.application:application-config-zoom-window-seconds config))))
(defun %composition-history-window-width (composition group)
  (let ((store
          (loop for key across
                (application-composition-history-keys composition)
                when (eq (first key) group)
                  return
                    (gethash key
                             (application-composition-history-index composition)))))
    (or (and store
             (ntop.shared.domain:history-store-window-width-seconds store))
        (gethash group
                 (application-composition-history-window-widths composition))
        (application-composition-initial-zoom-seconds composition))))
(defparameter *time-label-timer-seconds* 5)
(defparameter *time-label-timer-groups*
  '(:cpu :memory :gpu :network :disk-io :temperature))
(defun %start-time-label-timers (composition groups)
  (let ((now (funcall (application-composition-now composition))))
    (dolist (group groups composition)
      (setf (gethash group (application-composition-time-label-timers composition))
            now))))
(defun %time-label-timer-running-p (composition group)
  (let ((started-at
          (gethash group (application-composition-time-label-timers composition))))
    (and started-at
         (< (- (funcall (application-composition-now composition)) started-at)
            *time-label-timer-seconds*))))
(defun %history-groups-for-state (state)
  (let* ((selected (ntop.app.domain:app-state-selected-widget state))
         (view (gethash selected (ntop.app.domain:app-state-widget-v-states state))))
    (case selected
      (:cpu (quote (:cpu)))
      (:memory
       (if (eq view :gpu)
           (quote (:gpu :gpu-memory))
           (quote (:memory))))
      (:gpu (quote (:gpu)))
      (:network (quote (:network)))
      (:disks (and (eq view :disk-io-graph) (quote (:disk-io))))
      (:disk-io-graph (quote (:disk-io)))
      (:temperature (and (eq view :temperature-graph) (quote (:temperature))))
      (:temperature-graph (quote (:temperature))))))
(defun %history-stores-for-group (composition group)
  (loop for key across (application-composition-history-keys composition)
        when (eq (first key) group)
          collect
            (gethash key (application-composition-history-index composition))))
(defun %apply-history-operation (store kind value)
  (case kind
    (:zoom
     (case value
       (:in (ntop.shared.domain:history-zoom-in store))
       (:out (ntop.shared.domain:history-zoom-out store))
       (:reset (ntop.shared.domain:history-reset-zoom store))
       (otherwise
        (when (realp value)
          (ntop.shared.domain:history-set-window-width store value)))))
    (:history-scroll
     (case value
       (:backward (ntop.shared.domain:history-scroll-older store))
       (:forward (ntop.shared.domain:history-scroll-newer store))))
    (:return-to-now (ntop.shared.domain:history-go-current store))))
(defun %apply-history-intent (composition state intent)
  (when intent
    (case (first intent)
      (:pause
       (let ((paused-p (second intent)))
         (setf (application-composition-paused-p composition) paused-p
               (application-composition-frozen-snapshot composition)
               (if paused-p
                   (application-composition-latest-snapshot composition)
                   nil)
               (application-composition-frozen-previous-process-sample composition)
               (and paused-p
                    (application-composition-previous-process-sample composition))
               (application-composition-frozen-view composition)
               (and paused-p (%copy-live-composition-view composition)))
         (map nil
              (lambda (store)
                (if paused-p
                    (ntop.shared.domain:history-pause store)
                    (ntop.shared.domain:history-resume store)))
              (application-composition-history-stores composition))))
      (:history
       (let* ((kind (second intent))
              (value (third intent))
              (groups (%history-groups-for-state state))
              (stores
                (loop for group in groups
                      append (%history-stores-for-group composition group))))
         (if (eq kind :zoom)
             (when groups
               (%start-time-label-timers composition groups)
               (let* ((primary-group (first groups))
                      (primary-stores
                        (%history-stores-for-group composition primary-group))
                      (widths
                        (application-composition-history-window-widths composition))
                      (zoom-store
                        (or (first primary-stores)
                            (%make-composition-history-store
                             (application-composition-config composition))))
                      (current-width
                        (if primary-stores
                            (ntop.shared.domain:history-store-window-width-seconds
                             zoom-store)
                            (gethash primary-group widths
                                     (application-composition-initial-zoom-seconds
                                      composition))))
                      (window-width nil))
                 (unless primary-stores
                   (ntop.shared.domain:history-set-window-width
                    zoom-store current-width))
                 (%apply-history-operation zoom-store kind value)
                 (setf window-width
                       (ntop.shared.domain:history-store-window-width-seconds
                        zoom-store))
                 (dolist (group groups)
                   (setf (gethash group widths) window-width)
                   (map nil
                        (lambda (store)
                          (ntop.shared.domain:history-set-window-width
                           store window-width))
                        (%history-stores-for-group composition group)))
                 (setf (application-composition-zoom-seconds composition)
                       window-width
                       (ntop.app.domain:app-state-zoom-seconds state)
                       window-width)))
             (map nil
                  (lambda (store)
                    (%apply-history-operation store kind value))
                  stores)))))))
(defun %reset-composition-history (composition state)
  (let ((zoom-seconds (application-composition-initial-zoom-seconds composition)))
    (setf (fill-pointer (application-composition-history-stores composition)) 0
          (fill-pointer (application-composition-history-keys composition)) 0
          (application-composition-network-samples composition)
          (make-array 0 :adjustable t :fill-pointer 0)
          (application-composition-latest-snapshot composition) nil
          (application-composition-paused-p composition) nil
          (ntop.app.domain:app-state-paused-p state) nil
          (application-composition-frozen-snapshot composition) nil
          (application-composition-frozen-previous-process-sample composition) nil
          (application-composition-frozen-view composition) nil
          (application-composition-previous-disk-sample composition) nil
          (application-composition-previous-process-sample composition) nil
          (application-composition-latest-process-sample composition) nil
          (application-composition-disk-rows composition) nil
          (application-composition-clickable-areas composition) nil
          (application-composition-terminal-renderer composition) nil
          (application-composition-zoom-seconds composition) zoom-seconds
          (ntop.app.domain:app-state-zoom-seconds state)
          (ntop.shared.application:application-config-time-window-seconds
           (application-composition-config composition))
          (ntop.app.domain:app-state-scroll-offset state) 0)
    (clrhash (application-composition-history-index composition))
    (clrhash (application-composition-history-names composition))
    (clrhash (application-composition-history-window-widths composition))
    (clrhash (application-composition-gpu-memory-device-totals composition))
    (%start-time-label-timers composition *time-label-timer-groups*)))
(defparameter *memory-history-metrics*
    '((:ram ntop.memory.domain:memory-sample-ram-used-bytes
            ntop.memory.domain:memory-sample-ram-total-bytes)
      (:swap ntop.memory.domain:memory-sample-swap-used-bytes
             ntop.memory.domain:memory-sample-swap-total-bytes)
      (:cache ntop.memory.domain:memory-sample-cache-used-bytes
              ntop.memory.domain:memory-sample-cache-total-bytes)))
  (defun %ensure-composition-history (composition key name)
  (multiple-value-bind (store found-p)
      (gethash key (application-composition-history-index composition))
    (if found-p
        store
        (let* ((group (first key))
               (config (application-composition-config composition))
               (new-store (%make-composition-history-store config))
               (widths
                 (application-composition-history-window-widths composition)))
          (ntop.shared.domain:history-set-window-width
           new-store
           (gethash group widths
                    (application-composition-initial-zoom-seconds composition)))
          (setf (gethash group widths)
                (ntop.shared.domain:history-store-window-width-seconds new-store)
                (gethash key (application-composition-history-index composition))
                new-store
                (gethash key (application-composition-history-names composition))
                name)
          (vector-push-extend key (application-composition-history-keys composition))
          (vector-push-extend new-store
                              (application-composition-history-stores composition))
          new-store))))
  (defun %append-composition-history (composition key name record value)
    (multiple-value-bind (store found-p)
        (gethash key (application-composition-history-index composition))
      (when (or store value)
        (let ((store (or store (%ensure-composition-history composition key name))))
          (ntop.shared.domain:history-append store 0 record value)
          (when (and (application-composition-paused-p composition) (not found-p))
            (ntop.shared.domain:history-pause store))
          store))))
  (defun %history-samples-for (composition key)
    (let ((store (gethash key (application-composition-history-index composition))))
      (if store
          (ntop.shared.domain:history-slice store 0)
          #())))
  (defun %composition-current-snapshot (composition)
    (if (application-composition-paused-p composition)
        (application-composition-frozen-snapshot composition)
        (application-composition-latest-snapshot composition)))
  (defun %history-series-for (composition group kind)
    (loop for key across (composition-view-history-keys
                          (%composition-view composition))
          when (and (eq (first key) group) (eq (second key) kind))
            collect (ntop.ui:make-chart-series :name
                                               (gethash key
                                                        (application-composition-history-names
                                                         composition))
                                               :samples
                                               (%history-samples-for composition key))))
  (defun %record-cpu-history (composition record sample)
    (when sample
      (%append-composition-history composition
                                   '(:cpu :usage :average)
                                   "AVG"
                                   record
                                   (ntop.cpu.domain:cpu-sample-average-usage-percent
                                    sample))
      (loop for core in (ntop.cpu.domain:cpu-sample-core-values sample)
            for position from 0
            for index = (or (ntop.cpu.domain:cpu-core-value-core-index core) position)
            for name = (format nil "CPU~D" index)
            do (%append-composition-history composition
                                            (list :cpu :usage (list :core index))
                                            name
                                            record
                                            (ntop.cpu.domain:cpu-core-value-usage-percent
                                             core)))))
  (defun %record-memory-history (composition record sample)
    (when sample
      (dolist (metric *memory-history-metrics*)
        (destructuring-bind (name used-accessor total-accessor) metric
          (declare (ignore total-accessor))
          (%append-composition-history composition
                                       (list :memory name)
                                       (string-upcase (symbol-name name))
                                       record
                                       (funcall (symbol-function used-accessor) sample))))))
  (defun %record-network-history (composition record sample)
    (%append-composition-history composition '(:network :window) "Network" record 1)
    (when sample
      (let* ((samples (application-composition-network-samples composition))
             (sampled-at (ntop.shared.domain:sample-record-sampled-at sample))
             (last-sample
              (when (plusp (length samples))
                (aref samples (1- (length samples)))))
             (last-time
              (and last-sample
                   (ntop.shared.domain:sample-record-sampled-at last-sample))))
        (when (and last-time (< sampled-at last-time))
          (error "Network samples must arrive in chronological order."))
        (if (and last-time (= sampled-at last-time))
            (setf (aref samples (1- (length samples))) sample)
            (vector-push-extend (if last-sample
                                    (ntop.network.domain:share-network-interfaces
                                     sample last-sample)
                                    sample)
                                samples)))))
  (defun %record-disk-history (composition record sample)
    (let ((rows
            (ntop.disk.domain:disk-sample-rows
             (application-composition-previous-disk-sample composition)
             sample))
          (occurrences (make-hash-table :test (function equal))))
      (loop for row in rows
            for position from 0
            for disk-name = (getf row :disk)
            for id = (list disk-name
                           (1- (incf (gethash disk-name occurrences 0))))
            for name = (or disk-name (format nil "Disk~D" position))
            do (progn
                 (%append-composition-history
                  composition
                  (list :disk-io :read id)
                  name
                  record
                  (getf row :read-rate))
                 (%append-composition-history
                  composition
                  (list :disk-io :write id)
                  name
                  record
                  (getf row :write-rate))))
      (loop for key across (application-composition-history-keys composition)
            for (group nil id) = key
            when (and (eq group :disk-io)
                      (>= (second id) (gethash (first id) occurrences 0)))
              do (%append-composition-history
                  composition
                  key
                  (gethash key (application-composition-history-names composition))
                  record
                  nil))
      (setf (application-composition-disk-rows composition) rows)
      (when sample
        (setf (application-composition-previous-disk-sample composition)
              (ntop.disk.domain:carry-missing-disk-devices
               (application-composition-previous-disk-sample composition)
               sample)))))
  (defun %record-temperature-history (composition record sample)
    (when sample
      (loop for sensor in (ntop.temperature.domain:temperature-sample-sensors sample)
            for position from 0
            for id = (list (ntop.temperature.domain:temperature-sensor-name sensor)
                           position)
            for name = (or (first id) (format nil "Sensor~D" position))
            for value =
              (ntop.temperature.domain:temperature-sensor-temperature-celsius sensor)
            do (%append-composition-history
                composition
                (list :temperature :sensor id)
                name
                record
                value))))
  (defun %record-snapshot-history (composition snapshot)
  (check-type snapshot ntop.app.domain:collection-snapshot)
  (setf (application-composition-latest-snapshot composition) snapshot)
  (let* ((sampled-at (ntop.app.domain:collection-snapshot-sampled-at snapshot))
         (record (ntop.shared.domain:make-sample-record :sampled-at sampled-at))
         (process-sample
           (ntop.app.domain:collection-snapshot-process-sample snapshot)))
    (%record-cpu-history
     composition record
     (ntop.app.domain:collection-snapshot-cpu-sample snapshot))
    (%record-memory-history
     composition record
     (ntop.app.domain:collection-snapshot-memory-sample snapshot))
    (%record-gpu-history
     composition record
     (ntop.app.domain:collection-snapshot-gpu-sample snapshot))
    (%record-network-history
     composition record
     (ntop.app.domain:collection-snapshot-network-sample snapshot))
    (%record-disk-history
     composition record
     (ntop.app.domain:collection-snapshot-disk-sample snapshot))
    (%record-temperature-history
     composition record
     (ntop.app.domain:collection-snapshot-temperature-sample snapshot))
    (when process-sample
      (setf (application-composition-previous-process-sample composition)
            (application-composition-latest-process-sample composition)
            (application-composition-latest-process-sample composition)
            process-sample))
    (%trim-network-samples composition sampled-at)
    snapshot))
  (defun %trim-network-samples (composition sampled-at)
    (let* ((cutoff
            (- sampled-at
               (ntop.shared.application:application-config-retention-seconds
                (application-composition-config composition))))
           (retained
            (loop for sample across (application-composition-network-samples
                                     composition)
                  when (>= (ntop.shared.domain:sample-record-sampled-at sample) cutoff)
                    collect sample)))
      (setf (application-composition-network-samples composition) (make-array
                                                                   (length retained)
                                                                   :adjustable
                                                                   t
                                                                   :fill-pointer
                                                                   t
                                                                   :initial-contents
                                                                   retained))))
