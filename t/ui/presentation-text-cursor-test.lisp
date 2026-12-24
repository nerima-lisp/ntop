(in-package #:ntop.test)

(cl-weave:describe "Text of a grapheme cluster in screen cells"
  (cl-weave:it-each
      (("a" "a") ("界" "界") ("👍🏽" "👍") ("❤️" "❤") ("a🏽" "a ") ("👨‍👩‍👧" "👨") ("🇨🇦" "🇨🇦")
       (#.(coerce '(#\e #\Combining_Acute_Accent) 'string) "é")
       (#.(string #\Tab) "") ("" ""))
      "draws ~S as ~S"
      (grapheme expected)
    (cl-weave:expect (ntop.ui:grapheme-cell-text grapheme) :to-equal expected)))
