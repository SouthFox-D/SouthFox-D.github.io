(define-module (tests base)
  #:use-module (hole reader)
  #:use-module (hole sxml)
  #:use-module (srfi srfi-64))


;;;
;;; Test suite.
;;;

(test-begin "sxml-test")


(test-equal (hole/org->sxml "233") '((p "233")))

(test-equal (hole/org->sxml "* H1") '((h1 (@ (id "H1")) "H1")))

(test-equal
    (hole/org->sxml "- 1\n- 2\n- 3")
  '((ul (li "1") (li "2") (li "3"))))

(test-equal
    (hole/org->sxml "- 1\n- 2\n-3")
  '((ul (li "1") (li "2" "\n" "-3"))))

(test-equal
    (hole/org->sxml "1. 1\n2. 2\n3. 3")
  '((ol (li "1") (li "2") (li "3"))))

(test-equal
    (hole/org->sxml "1. 1\n2. 2\n3.3")
  '((ol (li "1") (li "2" "\n" "3.3"))))

(test-equal
    (sxml-attribute-ref 'id '(h1 (@ (id "H1")) "H1"))
  "H1")

(test-equal
    (hole/org->sxml "#+begin_src scheme\n(+ 1 2)\n#+end_src")
  '((pre (code (@ (class "language-scheme")) "(+ 1 2)"))))

(test-equal
    (hole/org->sxml "#+begin_src\nplain\n#+end_src")
  '((pre (code (@) "plain"))))

(test-equal
    (hole/org->sxml "#+bEgiN_src python\nx = 1\n#+enD_src")
  '((pre (code (@ (class "language-python")) "x = 1"))))

(test-equal
    (hole/org->sxml "#+begin_example\nhello\n#+end_example")
  '((pre "hello")))

(test-equal
    (hole/org->sxml "#+bEgiN_examPle\nhello\n#+enD_exaMple")
  '((pre "hello")))

(test-equal
    (hole/org->sxml "#+begin_verse\nhello\nworld\n#+end_verse")
  '((p (@ (class "verse")) "hello" (br) "world")))

(test-equal
    (hole/org->sxml "#+bEgiN_verse\nhello\nworld\n#+enD_veRse")
  '((p (@ (class "verse")) "hello" (br) "world")))

(test-equal
    (hole/org->sxml "#+begin_verse\n  indented line\n#+end_verse")
  '((p (@ (class "verse")) "  indented line")))

(test-equal
    (hole/org->sxml "#+begin_quote\nhello\n#+end_quote")
  '((blockquote (p "hello"))))

(test-equal
    (hole/org->sxml "#+begin_quote\nfirst\n\nsecond\n#+end_quote")
  '((blockquote (p "first") (p "second"))))

(test-equal
    (hole/org->sxml "#+bEgiN_quote\nhello\n#+enD_quote")
  '((blockquote (p "hello"))))

(test-equal
    (hole/org->sxml "#+begin_details\nhello\n#+end_details")
  '((details (p "hello"))))

(test-equal
    (hole/org->sxml "#+begin_details\n#+begin_summary\nsummary\n#+end_summary\nhello\n#+end_details")
  '((details (summary "summary") (p "hello"))))

(test-equal
    (hole/org->sxml "#+begin_details\n#+begin_summary\n*bold* text\n#+end_summary\nhello\n#+end_details")
  '((details (summary (strong "bold") " text") (p "hello"))))

(test-equal
    (hole/org->sxml "#+begin_details\nhello\n\nworld\n#+end_details")
  '((details (p "hello") (p "world"))))

(test-equal
    (hole/org->sxml "#+begin_details\n- 1\n- 2\n#+end_details")
  '((details (ul (li "1") (li "2")))))

(test-equal
    (hole/org->sxml "#+begin_details\n#+begin_details\n#+begin_summary\ninner\n#+end_summary\nhello\n#+end_details\nworld\n#+end_details")
  '((details (details (summary "inner") (p "hello")) (p "world"))))

(test-equal
    (hole/org->sxml "#+begin_details\nhello\n#+end_details\n\nafter")
  '((details (p "hello")) (p "after")))

(test-equal
    (hole/org->sxml "#+ATTR_HTML: :open t\n#+begin_details\n#+begin_summary\nsummary\n#+end_summary\nhello\n#+end_details")
  '((details (@ (open "t")) (summary "summary") (p "hello"))))

(test-equal
    (hole/org->sxml "[[https://foo/bar.jpg][foo]]")
  '(((figure (img (@ (src "https://foo/bar.jpg")
                     (alt "")
                     (href "https://foo/bar.jpg")
                     (class "external_link")))
      (figcaption (span "foo"))))))

(test-equal
    (hole/org->sxml "#+ATTR_HTML: :width 300\n[[https://foo/bar.jpg][foo]]")
  '((figure (img (@ (src "https://foo/bar.jpg")
                    (alt "")
                    (href "https://foo/bar.jpg")
                    (width "300")
                    (class "external_link")))
     (figcaption (span "foo")))))

(test-equal
    (hole/org->sxml "#+CAPTION: caption\n[[https://foo/bar.jpg]]")
  '((figure (img (@ (src "https://foo/bar.jpg")
                    (alt "")
                    (href "https://foo/bar.jpg")
                    (class "external_link")))
     (figcaption (span "caption")))))

(test-equal
    (hole/org->sxml "#+CAPTION: caption\n[[https://foo/bar.jpg][foo]]")
  '((figure (img (@ (src "https://foo/bar.jpg")
                    (alt "")
                    (href "https://foo/bar.jpg")
                    (class "external_link")))
     (figcaption (span "caption")))))

(test-equal
    (hole/org->sxml "[fn:1] footnote")
  '((div (@ (class "footnote"))
         (a (@ (href "#1r") (id "1") (class "footnote-number")
               (aria-label "脚注1")) "1")
         (div (@ (class "footnote-content"))
              (p " footnote")))))

(test-end "sxml-test")
