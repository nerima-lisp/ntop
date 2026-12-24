(in-package #:ntop.test)

(cl-weave:describe "application composition pause"
  (cl-weave:it "keeps the displayed collection snapshot fixed while paused"
    (let* ((drawn-snapshots nil)
           (config (ntop.shared.application:make-application-config))
           (composition
             (ntop.app.application:make-application-composition
              config
              :draw-screen
              (lambda (target draw-state draw-config snapshot columns rows reasons series)
                (declare
                 (ignore target draw-state draw-config columns rows reasons series))
                (push snapshot drawn-snapshots)
                nil)))
           (state (ntop.app.domain:make-app-state :selected-widget :cpu))
           (on-snapshot
             (ntop.app.application:application-composition-on-snapshot composition))
           (on-action
             (ntop.app.application:application-composition-on-action composition))
           (first-snapshot (%composition-test-snapshot 10d0 :cpu-usage 40d0))
           (second-snapshot (%composition-test-snapshot 20d0 :cpu-usage 60d0)))
      (funcall on-snapshot first-snapshot)
      (funcall on-action state
               (ntop.app.domain:make-app-action :kind :pause))
      (funcall on-snapshot second-snapshot)
      (%render-composition-test-instance composition state second-snapshot nil)
      (cl-weave:expect (eq (first drawn-snapshots) first-snapshot) :to-be t)
      (funcall on-action state
               (ntop.app.domain:make-app-action :kind :pause))
      (%render-composition-test-instance composition state second-snapshot nil)
      (cl-weave:expect (eq (first drawn-snapshots) second-snapshot) :to-be t)
      (cl-weave:expect
       (ntop.app.application::application-composition-frozen-snapshot composition)
       :to-be nil)))
)

(cl-weave:describe "resetting a frozen screen"
  (cl-weave:it "forgets the process sample that was frozen"
    (let ((session (%open-display-session '())))
      (%display-session-collect session 5d0 (%display-family))
      (%table-session-press session "f")
      (flet ((frozen ()
               (ntop.app.application::application-composition-frozen-previous-process-sample
                (%table-session-composition session))))
        (cl-weave:expect (null (frozen)) :to-be nil)
        (funcall (ntop.app.application:application-composition-on-action
                  (%table-session-composition session))
                 (%table-session-state session)
                 (ntop.app.domain:make-app-action
                  :kind :navigation :value :reset-collection))
        (cl-weave:expect (frozen) :to-be nil)))))

(defun %pause-test-snapshot (sampled-at scale device-count)
  "Return a snapshot with DEVICE-COUNT devices of each kind and values set by SCALE."
  (flet ((devices (function)
           (loop for index below device-count collect (funcall function index))))
    (ntop.app.domain:make-collection-snapshot
     :sampled-at sampled-at
     :cpu-sample
     (ntop.cpu.domain:make-cpu-sample
      :sampled-at sampled-at
      :average-usage-percent scale
      :core-values (devices (lambda (index)
                              (ntop.cpu.domain:make-cpu-core-value
                               :core-index index :usage-percent scale))))
     :memory-sample
     (ntop.memory.domain:make-memory-sample
      :sampled-at sampled-at :ram-used-bytes scale :ram-total-bytes 100)
     :gpu-sample
     (ntop.gpu.domain:make-gpu-sample
      :sampled-at sampled-at
      :devices (devices (lambda (index)
                          (ntop.gpu.domain:make-gpu-device
                           :name (format nil "gpu~D" index)
                           :usage-percent scale
                           :memory-used-bytes scale
                           :memory-total-bytes (* 100 scale)))))
     :network-sample
     (ntop.network.domain:make-network-sample :sampled-at sampled-at :interfaces nil)
     :disk-sample
     (ntop.disk.domain:make-disk-sample
      :sampled-at sampled-at
      :mounts (devices (lambda (index)
                         (ntop.disk.domain:make-disk-mount
                          :device-name (format nil "/dev/disk~D" index)
                          :filesystem-type "apfs"
                          :io-key (format nil "disk~D" index))))
      :devices (devices (lambda (index)
                          (ntop.disk.domain:make-disk-device
                           :device-name (format nil "disk~D" index)
                           :read-bytes (* 1000 scale)
                           :write-bytes (* 1000 scale)))))
     :temperature-sample
     (ntop.temperature.domain:make-temperature-sample
      :sampled-at sampled-at
      :sensors (devices (lambda (index)
                          (ntop.temperature.domain:make-temperature-sensor
                           :name (format nil "sensor~D" index)
                           :temperature-celsius scale)))))))

(defun %pause-test-frames ()
  "Return what is drawn before a pause, late in the pause, and after it."
  (let* ((drawn nil)
         (config (ntop.shared.application:make-application-config))
         (composition
           (ntop.app.application:make-application-composition
            config
            :draw-screen
            (lambda (target state config snapshot columns rows reasons series)
              (declare (ignore target state config snapshot columns rows))
              (push (acons :reasons reasons series) drawn)
              nil)))
         (state (ntop.app.domain:make-app-state :selected-widget :cpu))
         (last-snapshot (%pause-test-snapshot 9000d0 40 2)))
    (flet ((record (snapshot)
             (funcall
              (ntop.app.application:application-composition-on-snapshot composition)
              snapshot))
           (toggle-pause ()
             (funcall
              (ntop.app.application:application-composition-on-action composition)
              state (ntop.app.domain:make-app-action :kind :pause)))
           (draw (snapshot reasons)
             (%render-composition-test-instance composition state snapshot reasons)))
      (record (%pause-test-snapshot 10d0 10 1))
      (record (%pause-test-snapshot 11d0 20 1))
      (draw (%pause-test-snapshot 11d0 20 1) nil)
      (toggle-pause)
      (record (%pause-test-snapshot 12d0 30 2))
      (record last-snapshot)
      (let ((reasons (ntop.app.application::%make-application-unavailability-reasons
                      :gpu :disabled)))
        (draw last-snapshot reasons)
        (toggle-pause)
        (draw last-snapshot reasons)))
    (reverse drawn)))

(cl-weave:describe "Values while the screen is frozen"
  (cl-weave:it-each
      ((:cpu) (:memory) (:gpu) (:network) (:disks) (:disk-io-graph)
       (:temperature-graph) (:reasons))
      "keeps ~A as it was when the pause began and follows new samples after it"
      (key)
    (destructuring-bind (before paused resumed)
        (mapcar (lambda (frame) (cdr (assoc key frame))) (%pause-test-frames))
      (cl-weave:expect (equalp before paused) :to-be t)
      (cl-weave:expect (equalp before resumed) :to-be nil))))
