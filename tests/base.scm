(define-module (tests base)
  #:use-module (hole reader)
  #:use-module (hole sxml)
  #:use-module ((hole html) #:select (sxml->html-string))
  #:use-module (srfi srfi-64)
  #:use-module (ice-9 regex))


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

;;;
;;; Export snippets: @@backend:value@@
;;;

(test-equal
    (hole/org->sxml "pre @@html:<ruby>好<rt>hǎo</rt></ruby>@@ post")
  '((p "pre " (raw "<ruby>好<rt>hǎo</rt></ruby>") " post")))

(test-equal
    (sxml->html-string (hole/org->sxml "a & <b> @@html:<i>x</i>@@ c"))
  "<p>a &amp; &lt;b&gt; <i>x</i> c</p>")

(test-equal (hole/org->sxml "@@latex:foo@@") '((p)))
(test-equal
    (hole/org->sxml "@@html:visible@@ @@latex:hidden@@")
  '((p (raw "visible") " ")))

(test-equal
    (hole/org->sxml "@@html:<b>*strong* /em/ [[link]]</b>@@")
  '((p (raw "<b>*strong* /em/ [[link]]</b>"))))

(test-equal
    (hole/org->sxml "@@html:<b>{{{macro}}}</b>@@")
  '((p (raw "<b>{{{macro}}}</b>"))))

(test-equal
    (sxml->html-string (hole/org->sxml "@@html:<b>"))
  "<p>@@html:&lt;b&gt;</p>")
(test-equal
    (sxml->html-string (hole/org->sxml "@@html@@ tail"))
  "<p>@@html@@ tail</p>")
(test-equal (hole/org->sxml "end @@") '((p "end " "@" "@")))
(test-equal (hole/org->sxml "@@ *em* @@") '((p "@" "@" " " (strong "em") " " "@" "@")))
(test-equal (hole/org->sxml "@@html: tail") '((p "@" "@" "html: tail")))

(test-equal
    (hole/org->sxml "* H @@html:<i>i</i>@@")
  '((h1 (@ (id "H")) "H " (raw "<i>i</i>"))))

(test-equal (hole/org->sxml "@@html:x@@tail") '((p (raw "x") "tail")))
(test-equal (hole/org->sxml "@ x @@html:y@@") '((p "@" " x " (raw "y"))))

(test-equal (hole/org->sxml "@@html:a@b@@") '((p (raw "a@b"))))
(test-equal (hole/org->sxml "@@html:a\\@b@@") '((p (raw "a@b"))))
(test-equal (hole/org->sxml "@@html:@@") '((p (raw ""))))
(test-equal (hole/org->sxml "@@html:a@@@") '((p (raw "a") "@")))
(test-equal (hole/org->sxml "@@html:a@@@@") '((p (raw "a") "@" "@")))

(test-equal
    (sxml->html-string (hole/org->sxml "@@ html:x@@"))
  "<p>@@ html:x@@</p>")

(test-equal (hole/org->sxml "* H @@latex:x@@") '((h1 (@ (id "H")) "H ")))
(test-equal (hole/org->sxml "- a @@latex:x@@") '((ul (li "a "))))
(test-equal (hole/org->sxml "- a @@html:<b>b</b>@@")
  '((ul (li "a " (raw "<b>b</b>")))))

(test-equal (hole/org->sxml "*a @@latex:x@@*") '((p (strong "a @@latex:x@@"))))



;;;
;;; Site-level Org macros: `{{{name}}}' / `{{{name(args)}}}'
;;;

(define %rb-macros
  '((rb . "@@html:<ruby>$1<rt>$2</rt></ruby>@@")))

(test-equal
    (hole/org->sxml "{{{rb(好,hǎo)}}}" #:macros %rb-macros)
  '((p (raw "<ruby>好<rt>hǎo</rt></ruby>"))))

(test-equal
    (hole/org->sxml "今天天气真{{{rb(好,hǎo)}}}。" #:macros %rb-macros)
  '((p "今天天气真" (raw "<ruby>好<rt>hǎo</rt></ruby>") "。")))

(test-equal
    (hole/org->sxml "x {{{b}}} y" #:macros '((b . "*bold*")))
  '((p "x " (strong "bold") " y")))

(test-equal
    (hole/org->sxml "{{{RB(x)}}}" #:macros '((rb . "@@html:<b>$1</b>@@")))
  '((p (raw "<b>x</b>"))))
(test-equal
    (hole/org->sxml "{{{rb(x)}}}" #:macros '(("RB" . "@@html:<b>$1</b>@@")))
  '((p (raw "<b>x</b>"))))

(test-equal
    (sxml->html-string
     (hole/org->sxml "{{{t(a,b)}}} [{{{t}}}]" #:macros '((t . "[$1][$2][$3]"))))
  "<p>[a][b][] [[][][]]</p>")

(test-equal
    (hole/org->sxml "{{{e(x\\,y)}}}" #:macros '((e . "<$1>")))
  '((p "<x,y>")))
(test-equal
    (sxml->html-string
     (hole/org->sxml "{{{p( a  b , c )}}}" #:macros '((p . "[$1][$2]"))))
  "<p>[a b][c]</p>")
;; recursion through the inline parser
(test-equal
    (sxml->html-string
     (hole/org->sxml "{{{a}}}" #:macros '((a . "A{{{b}}}") (b . "B"))))
  "<p>AB</p>")

(test-assert "undefined macro errors"
  (catch #t
    (lambda () (hole/org->sxml "{{{nope}}}") #f)
    (lambda args #t)))
(test-assert "undefined macro error names the macro"
  (catch #t
    (lambda () (hole/org->sxml "{{{nope}}}") #f)
    (lambda (key . args)
      (let ((message (apply format #f "~a ~a" (cdr args))))
        (string-contains message "nope")))))

(test-assert "direct circular macro errors"
  (catch #t
    (lambda () (hole/org->sxml "{{{a}}}" #:macros '((a . "A{{{a}}}"))) #f)
    (lambda args #t)))
(test-assert "indirect circular macro errors"
  (catch #t
    (lambda () (hole/org->sxml "{{{a}}}" #:macros '((a . "{{{b}}}") (b . "{{{a}}}"))) #f)
    (lambda args #t)))

(test-equal
    (sxml->html-string (hole/org->sxml "{{{a}}} {{{a}}}" #:macros '((a . "A"))))
  "<p>A A</p>")

(test-equal
    (sxml->html-string
     (hole/org->sxml "{{{1abc}}} {{{foo bar}}} {{{o}}}ok" #:macros '((o . "O"))))
  "<p>{{{1abc}}} {{{foo bar}}} Ook</p>")
(test-equal
    (sxml->html-string (hole/org->sxml "{{{rb(}}}" #:macros %rb-macros))
  "<p>{{{rb(}}}</p>")
(test-equal
    (sxml->html-string (hole/org->sxml "a { b } c" #:macros '((b . "X"))))
  "<p>a { b } c</p>")
(test-equal
    (hole/org->sxml "=x {{{a}}}=" #:macros '((a . "X")))
  '((p (code "x {{{a}}}"))))
(test-equal
    (hole/org->sxml "{{{c}}}" #:macros '((c . "=x {{{a}}}=") (a . "X")))
  '((p (code "x {{{a}}}"))))

(test-equal
    (hole/org->sxml "#+begin_src scheme\n{{{a}}}\n#+end_src" #:macros '((a . "X")))
  '((pre (code (@ (class "language-scheme")) "{{{a}}}"))))
(test-equal
    (hole/org->sxml "#+begin_example\n{{{a}}}\n#+end_example" #:macros '((a . "X")))
  '((pre "{{{a}}}")))

(test-equal
    (hole/org->sxml "@@html:{{{a}}}@@" #:macros '((a . "X")))
  '((p (raw "{{{a}}}"))))

(test-equal
    (sxml->html-string (hole/org->sxml "* H {{{a}}}" #:macros '((a . "X"))))
  "<h1 id=\"HX\">H X</h1>")

(test-equal
    (sxml->html-string (hole/org->sxml "- item {{{a}}}" #:macros '((a . "X"))))
  "<ul><li>item X</li></ul>")

(test-equal "emphasis markers fall back to literal text"
  (map (lambda (marker)
         (sxml->html-string
          (hole/org->sxml (string-append "a " marker " b"))))
       '("*" "/" "=" "~" "_" "+"))
  (list "<p>a * b</p>"
        "<p>a / b</p>"
        "<p>a = b</p>"
        "<p>a ~ b</p>"
        "<p>a _ b</p>"
        "<p>a + b</p>"))
(test-equal "lone bracket, entity, at-sign, brace fall back literally"
  (list (sxml->html-string (hole/org->sxml "a [ b"))
        (sxml->html-string (hole/org->sxml "a & b"))
        (sxml->html-string (hole/org->sxml "&nope;"))
        (sxml->html-string (hole/org->sxml "a @ b"))
        (sxml->html-string (hole/org->sxml "a { b")))
  (list "<p>a [ b</p>"
        "<p>a &amp; b</p>"
        "<p>&amp;nope;</p>"
        "<p>a @ b</p>"
        "<p>a { b</p>"))
(test-equal "unclosed link falls back literally"
  (sxml->html-string (hole/org->sxml "x [[foo"))
  "<p>x [[foo</p>")
(test-equal "numeric entity still renders"
  (sxml->html-string (hole/org->sxml "&#65; ok"))
  "<p>A ok</p>")
(test-equal "backslash before a non-punctuation char stays literal"
  (sxml->html-string (hole/org->sxml "a \\ z"))
  "<p>a \\ z</p>")

(test-equal "src block keeps markup literal"
  (hole/org->sxml "#+begin_src scheme\n(a *b*) {{{x}}} @@html:y@@\n#+end_src")
  '((pre (code (@ (class "language-scheme"))
               "(a *b*) {{{x}}} @@html:y@@"))))
(test-equal "snippet value keeps macro references literal"
  (hole/org->sxml "@@html:<b>{{{x}}}</b>@@")
  '((p (raw "<b>{{{x}}}</b>"))))
(test-equal "verse keeps markup literal"
  (hole/org->sxml "#+begin_verse\n*v* {{{x}}}\n#+end_verse")
  '((p (@ (class "verse")) "*v* {{{x}}}")))

(test-equal "macro output at line start opens emphasis"
  (sxml->html-string (hole/org->sxml "{{{b}}} x" #:macros '((b . "*bold*"))))
  "<p><strong>bold</strong> x</p>")


(test-end "sxml-test")
