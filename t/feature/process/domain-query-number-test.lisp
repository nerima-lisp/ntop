(in-package #:ntop.test)

(defun %query-matches-p (query)
  "Return whether QUERY keeps a row at 42.5% CPU and 1 GiB of memory, or :ERROR."
  (ntop.process.domain:compile-process-search
   query nil nil nil nil
   (lambda (predicate)
     (and (funcall predicate (process-query-test-row :default)) t))
   (constantly :error)))

;; btm 0.15.0: src/widgets/process_table/query/prefix.rs, Prefix::process.
(cl-weave:describe "process search values read as btm reads them"
  (cl-weave:it-each
      (("user = \"" (:match :user ""))
       ("pid = \"1" (:match :pid "1"))
       ("user = \"a  and cpu > 5" (:match :user "a and cpu > 5"))
       ("state != \"zzz" (:not (:match :state "zzz"))))
      "reads the unclosed quotation of ~S to the end"
      (query ast)
    (cl-weave:expect
     (nth-value 0 (ntop.process.domain::parse-process-search query))
     :to-equal ast))
  (cl-weave:it-each
      (("pid \"" (:match :pid "\""))
       ("pid \"1" (:and (:match :pid "\"") (:match :name "1")))
       ("user \"(a) b" (:and (:match :user "\"") (:match :name "(a)") (:match :name "b")))
       ("user = b or state \"a"
        (:and (:or (:match :user "b") (:match :state "\"")) (:match :name "a")))
       ("!(pid \"1 )" (:not (:and (:match :pid "\"") (:match :name "1"))))
       ("pid \" ! a" (:and (:match :pid "\"") (:not (:match :name "a"))))
       ("pid \"user != a" (:and (:match :pid "\"") (:not (:match :user "a")))))
      "reads the quotation mark of ~S as the value and the rest as more terms"
      (query ast)
    (cl-weave:expect
     (nth-value 0 (ntop.process.domain::parse-process-search query))
     :to-equal ast))
  (cl-weave:it "reports a bad expression inside an unclosed quotation at its place"
    (ntop.process.domain:compile-process-search
     "user = \"[a" t nil nil nil
     (lambda (predicate)
       (declare (ignore predicate))
       (cl-weave:expect :compiled :to-be :rejected))
     (lambda (syntax-error)
       (cl-weave:expect
        (<= 8
            (ntop.process.domain:process-search-syntax-error-start-offset syntax-error)
            (ntop.process.domain:process-search-syntax-error-end-offset syntax-error)
            10)
        :to-be t))))
  (cl-weave:it-each
      (("cpu > 1e400" nil) ("cpu < 1e400" t) ("cpu = 1e400" nil) ("cpu != 1e400" t)
       ("cpu > -1e400" t) ("cpu < 1e99999999999999999999" t)
       ("cpu > 1e-400" t) ("cpu > 1e-99999999999999999999" t)
       ("cpu < 0e99999999999999999999" nil)
       ("cpu > inf" nil) ("cpu < +INF" t) ("cpu > -inf" t) ("cpu <= Infinity" t)
       ("cpu > nan" nil) ("cpu < NaN" nil) ("cpu = -nan" nil) ("cpu != nan" nil)
       ("!(cpu > nan)" t)
       ("memb < 1e308 tb" t) ("memb > 1e308 tb" nil) ("memb < inf gb" t)
       ("memb != nan gb" nil) ("memb >= 1 gib" t))
      "compares a row with the number of ~S: ~S"
      (query expected)
    (cl-weave:expect (%query-matches-p query) :to-be expected))
  (cl-weave:it "rounds a number near the largest double float as IEEE 754 does"
    (cl-weave:expect
     (mapcar #'ntop.process.domain::%process-search-double
             (list (+ (rational most-positive-double-float) 1)
                   (- (expt 2 1024) (expt 2 970))
                   (- (expt 2 970) (expt 2 1024))))
     :to-equal
     (list most-positive-double-float
           sb-ext:double-float-positive-infinity
           sb-ext:double-float-negative-infinity)))
  (cl-weave:it-each (("cpu>inf") ("cpu>-inf") ("cpu!=nan"))
      "prints ~S back"
      (query)
    (cl-weave:expect
     (ntop.process.domain::print-process-search-ast
      (ntop.process.domain::parse-process-search query))
     :to-equal query)))
