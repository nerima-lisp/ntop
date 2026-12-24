(in-package #:ntop.test)

(defun %gpu-test-bytes (gib)
  (round (* gib 1024 1024 1024)))

(defun %gpu-test-reading (label usage used-gib &optional capacity-gib)
  (ntop.ui:make-gpu-reading
   :label label
   :usage-percent usage
   :memory-used-bytes (and used-gib (%gpu-test-bytes used-gib))
   :memory-capacity-bytes (and capacity-gib (%gpu-test-bytes capacity-gib))))

(cl-weave:describe "GPU reading"
  (cl-weave:it-each
   ((("GPU" 33 27/10 24) ("GPU" 33 27/10 24) t)
    (("GPU" nil nil nil) ("GPU" nil nil nil) t)
    (("GPU" 33 27/10 24) ("GPU1" 33 27/10 24) nil)
    (("GPU" 33 27/10 24) ("GPU" 34 27/10 24) nil)
    (("GPU" 33 27/10 24) ("GPU" nil 27/10 24) nil)
    (("GPU" nil 27/10 24) ("GPU" 33 27/10 24) nil)
    (("GPU" 33 27/10 24) ("GPU" 33 1 24) nil)
    (("GPU" 33 27/10 24) ("GPU" 33 nil 24) nil)
    (("GPU" 33 nil 24) ("GPU" 33 27/10 24) nil)
    (("GPU" 33 27/10 24) ("GPU" 33 27/10 8) nil)
    (("GPU" 33 27/10 24) ("GPU" 33 27/10 nil) nil))
   "compares ~S with ~S by value: ~A"
   (left right expected)
   (cl-weave:expect
    (equalp (apply #'%gpu-test-reading left) (apply #'%gpu-test-reading right))
    :to-be expected)))

(cl-weave:describe "GPU legend"
  (cl-weave:it-each
   ((33 27/10 24 "GPU: 33% use 2.7GiB/24.0GiB")
    (33 27/10 nil "GPU: 33% use 2.7GiB")
    (33 nil nil "GPU: 33% use")
    (33 nil 24 "GPU: 33% use")
    (nil 27/10 nil "GPU: 2.7GiB")
    (nil 27/10 24 "GPU: 2.7GiB/24.0GiB")
    (nil nil nil nil)
    (nil nil 24 nil)
    (100 27/10 nil "GPU: 100% use 2.7GiB")
    (0 0 24 "GPU:  0% use 0.0GiB/24.0GiB")
    (32.5d0 nil nil "GPU: 33% use")
    (99.5d0 nil nil "GPU: 100% use")
    (0.4d0 nil nil "GPU:  0% use"))
   "formats usage ~S, used ~S GiB, and capacity ~S GiB"
   (usage used capacity expected)
   (cl-weave:expect
    (ntop.ui:format-gpu-legend (%gpu-test-reading "GPU" usage used capacity))
    :to-equal expected))

  (cl-weave:it "labels each of several GPUs"
    (cl-weave:expect
     (mapcar #'ntop.ui:format-gpu-legend
             (list (%gpu-test-reading "GPU0" 33 27/10 24)
                   (%gpu-test-reading "GPU1" 5 1 8)))
     :to-equal '("GPU0: 33% use 2.7GiB/24.0GiB" "GPU1:  5% use 1.0GiB/8.0GiB")))

  (cl-weave:it "keeps a zero capacity out of the text"
    (cl-weave:expect
     (ntop.ui:format-gpu-legend (%gpu-test-reading "GPU" 33 1 0))
     :to-equal "GPU: 33% use 1.0GiB")))

(cl-weave:describe "GPU reading"
  (cl-weave:it-each
   ((:memory-used-bytes -1) (:memory-capacity-bytes -1))
   "rejects ~S ~D"
   (key bytes)
   (cl-weave:expect (lambda () (apply #'ntop.ui:make-gpu-reading (list key bytes)))
                    :to-throw 'type-error)))

(cl-weave:describe "GPU title text"
  (cl-weave:it-each
   ((14 "GPU 33% 2.7GiB") (13 "GPU 33%") (7 "GPU 33%") (6 nil) (0 nil) (-3 nil))
   "fits one GPU into ~D columns"
   (width expected)
   (cl-weave:expect
    (ntop.ui:format-gpu-title (list (%gpu-test-reading "GPU" 33 27/10 24)) width)
    :to-equal expected))

  (cl-weave:it-each
   ((40 "GPU0 33% 2.7GiB  GPU1 1.0GiB  GPU2 100%")
    (38 "GPU0 33%  GPU1 1.0GiB  GPU2 100%")
    (32 "GPU0 33%  GPU1 1.0GiB  GPU2 100%")
    (31 "GPU0 33%  GPU1 1.0GiB")
    (20 "GPU0 33%")
    (7 nil))
   "drops memory before trailing GPUs in ~D columns"
   (width expected)
   (cl-weave:expect
    (ntop.ui:format-gpu-title
     (list (%gpu-test-reading "GPU0" 33 27/10)
           (%gpu-test-reading "GPU1" nil 1)
           (%gpu-test-reading "GPU2" 100 nil))
     width)
    :to-equal expected))

  (cl-weave:it "skips GPUs without values and keeps the discovery numbers"
    (cl-weave:expect
     (ntop.ui:format-gpu-title
      (list (%gpu-test-reading "GPU0" nil nil 24)
            (%gpu-test-reading "GPU1" 5 nil))
      40)
     :to-equal "GPU1 5%")))
