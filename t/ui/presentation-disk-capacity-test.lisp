(in-package #:ntop.test)

(cl-weave:describe "Disk capacity decimals"
  (cl-weave:it "shows two decimals below one hundred of a unit"
    (cl-weave:expect (ntop.ui:format-disk-capacity 3250000000000) :to-equal "3.25TB")
    (cl-weave:expect (ntop.ui:format-disk-capacity 21030000) :to-equal "21.03MB"))
  (cl-weave:it "shows one decimal from one hundred of a unit"
    (cl-weave:expect (ntop.ui:format-disk-capacity 748700000000) :to-equal "748.7GB")
    (cl-weave:expect (ntop.ui:format-disk-capacity 100000000000) :to-equal "100GB"))
  (cl-weave:it "drops trailing zeros together with the point"
    (cl-weave:expect (ntop.ui:format-disk-capacity 4000000000000) :to-equal "4TB")
    (cl-weave:expect (ntop.ui:format-disk-capacity 4500000000) :to-equal "4.5GB"))
  (cl-weave:it "keeps zero as a bare byte count"
    (cl-weave:expect (ntop.ui:format-disk-capacity 0) :to-equal "0B"))
  (cl-weave:it "does not carry to the next unit after rounding"
    (cl-weave:expect (ntop.ui:format-disk-capacity 999960000000) :to-equal "1000GB"))
  (cl-weave:it "shows no decimals from one thousand of the largest unit"
    (cl-weave:expect (ntop.ui:format-disk-capacity 1234400000000000) :to-equal "1234TB"))
  (cl-weave:it "never truncates a value in the Total column"
    (cl-weave:expect
     (every (lambda (bytes)
              (<= (ntop.ui:measure-table-text (ntop.ui:format-disk-capacity bytes)) 9))
            '(999 999994000 99999000000 999960000000 999900000000000 9999000000000000))
     :to-be t)))
