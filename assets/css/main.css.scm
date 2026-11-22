(use-modules (srfi srfi-1))

(define (css-atom x)
  (cond ((string? x) x)
        ((number? x) (number->string x))
        ((symbol? x) (symbol->string x))
        (else (error "css: unknown atom" x))))

(define (css-tag? tag x)
  (and (pair? x) (eq? tag (car x))))

(define (css-value-string value)
  (cond
   ((not (pair? value)) (css-atom value))
   ((eq? (car value) 'commas)
    (string-join (map css-value-string (cdr value)) ", "))
   ((eq? (car value) 'spaces) (css-values (cdr value)))
   (else
    (string-append (css-atom (car value)) "("
                   (string-join (map css-value-string (cdr value)) ", ") ")"))))

(define (css-values values)
  (string-join (map css-value-string values) " "))

(define (css-selector-string selector)
  (if (pair? selector)
      (string-join (map css-atom selector) " ")
      (css-atom selector)))

(define (css-selector-strings spec)
  (if (pair? spec)
      (map css-selector-string spec)
      (list (css-selector-string spec))))

(define* (css-write node indent compact? port #:optional (scope #f))
  (define (end) (unless compact? (newline port)))
  (define (pad n) (if compact? "" (make-string (* 2 n) #\space)))
  (define (open head) (format port "~a~a{" (pad indent) head) (end))
  (define (close) (format port "~a}" (pad indent)) (end))
  (define (declaration decl)
    (format port "~a~a:~a~a;" (pad (1+ indent)) (css-atom (car decl))
            (if compact? "" " ") (css-values (cdr decl)))
    (end))
  (define (nested child) (css-write child (1+ indent) compact? port))
  (define (declarations children) (for-each declaration children))
  (define (rule selectors body)
    (open (string-append
           (string-join
            (map (lambda (selector)
                   (if scope (string-append scope " " selector) selector))
                 selectors)
            ",")
           (if compact? "" " ")))
    (declarations body)
    (close))
  (cond
   ((null? node) #f)
   ((css-tag? 'media node)
    (open (string-append "@media " (cadr node)))
    (for-each nested (cddr node))
    (close))
   ((css-tag? 'font-face node)
    (open "@font-face")
    (declarations (cdr node))
    (close))
   ((css-tag? 'theme node)
    (let ((scope (string-append "[data-theme='" (css-atom (cadr node)) "']")))
      (for-each
       (lambda (child)
         (if (css-tag? 'self child)
             (css-write (cons scope (cdr child)) indent compact? port)
             (css-write child indent compact? port scope)))
       (cddr node))))
   (else (rule (css-selector-strings (car node)) (cdr node)))))

(define (css-write-stylesheet nodes compact? port)
  (for-each (lambda (node) (css-write node 0 compact? port)) nodes))

(define variables-css
  `((:root (--sans-font
            "-apple-system, BlinkMacSystemFont, \"Avenir Next\", Avenir, \"Nimbus Sans L\", Roboto, \"Noto Sans\", \"Segoe UI\", Arial, Helvetica, \"Helvetica Neue\", sans-serif")
           (--mono-font "Consolas, Menlo, Monaco, \"Andale Mono\", \"Ubuntu Mono\", monospace")
           (--main-font (var --sans-font))
           (--code-font (var --mono-font))
           (--standard-border-radius 5px)
           (--border-width 1px)
           (--bg "#fff")
           (--accent-bg "#f5f7ff")
           (--text "#212121")
           (--text-light "#585858")
           (--border "#898ea4")
           (--accent "#0d47a1")
           (--accent-hover "#1266e2")
           (--accent-visited "#5c6bc0")
           (--accent-text (var --bg))
           (--code "#d81b60")
           (--preformatted "#444")
           (--marked "#ffdd33")
           (--disabled "#efefef"))
    (media "(prefers-color-scheme: dark)"
           (:root (color-scheme dark)
                  (--bg "#212121")
                  (--accent-bg "#2b2b2b")
                  (--text "#dcdcdc")
                  (--text-light "#ababab")
                  (--accent "#ffb300")
                  (--accent-hover "#ffe099")
                  (--accent-visited "#bcaaa4")
                  (--accent-text (var --bg))
                  (--code "#f06292")
                  (--preformatted "#ccc")
                  (--disabled "#111"))
           ((img video) (opacity 0.8)))))

(define base-css
  `(((* *::before *::after) (box-sizing border-box))
    ((textarea select input progress)
     (appearance none)
     (-webkit-appearance none)
     (-moz-appearance none))
    (html
     (font-family (var --main-font))
     (scroll-behavior smooth))
    (body (color (var --text))
          (background-color (var --bg))
          (font-size 1.15rem)
          (line-height 1.5)
          (grid-template-columns 1fr (min 45rem 90%) 1fr)
          (margin 0))
    ("body > header"
     (background-color (var --accent-bg))
     (border-bottom (var --border-width) solid (var --border))
     (text-align center))
    ("body > header h1" (max-width 1200px) (margin 1rem auto))
    ("body > header p" (max-width 40rem) (margin 1rem auto))
    (main (padding-top 1.5rem))
    ("body > footer"
     (margin-top 4rem)
     (padding 2rem 1rem 1.5rem 1rem)
     (color (var --text-light))
     (font-size 0.9rem)
     (text-align center)
     (border-top (var --border-width) solid (var --border)))
    (h1 (font-size 3rem))
    (h2 (font-size 2.6rem) (margin-top 3rem))
    (h3 (font-size 2rem) (margin-top 3rem))
    (h4 (font-size 1.44rem))
    (h5 (font-size 1.15rem))
    (h6 (font-size 0.96rem))
    (p (margin 1.5rem 0))
    ((p h1 h2 h3 h4 h5 h6) (overflow-wrap break-word))
    ((h1 h2 h3) (line-height 1.1))
    (media "only screen and (max-width: 720px)"
           (h1 (font-size 2.5rem))
           (h2 (font-size 2.1rem))
           (h3 (font-size 1.75rem))
           (h4 (font-size 1.25rem)))
    (a (color (var --accent)))
    (".content a:visited" (color (var --accent-visited "#7882a4")))
    (a:hover (text-decoration none))
    (a.external_link::after (content "\"\\2197\" / \"\"") (font-size 0.8em))
    (.footnote
     (display flex)
     (align-items baseline)
     (gap 0.75rem))
    (".footnote .footnote-number"
     (display block)
     (flex 0 0 2rem)
     (text-align right)
     (padding 0.5rem)
     (margin -0.5rem))
    (".footnote .footnote-content" (flex 1))
    (".footnote .footnote-content p" (margin 0))
    ("abbr[title]"
     (cursor help)
     (text-decoration-line underline)
     (text-decoration-style dotted))))

(define navigation-css
  `(("header nav" (font-size 1rem) (line-height 2) (padding 1rem 0 0 0))
    (("header nav ul" "header nav ol")
     (align-content space-around)
     (align-items center)
     (display flex)
     (flex-direction row)
     (flex-wrap wrap)
     (justify-content center)
     (list-style-type none)
     (margin 0)
     (padding 0))))

(define content-css
  `(((aside details pre progress)
     (background-color (var --accent-bg))
     (border (var --border-width) solid (var --border))
     (border-radius (var --standard-border-radius))
     (margin-bottom 1rem))
    (aside (font-size 1rem)
           (width 30%)
           (padding 0 15px)
           (margin-inline-start 15px)
           (float right))
    ("*[dir=\"rtl\"] aside" (float left))
    (media "only screen and (max-width: 720px)"
           (aside (width 100%) (float none) (margin-inline-start 0)))
    ((article fieldset dialog)
     (border (var --border-width) solid (var --border))
     (padding 1rem)
     (border-radius (var --standard-border-radius))
     (margin-bottom 1rem))
    (("article h2:first-child" "section h2:first-child"
      "article h3:first-child" "section h3:first-child")
     (margin-top 1rem))
    (section
     (border-top (var --border-width) solid (var --border))
     (border-bottom (var --border-width) solid (var --border))
     (padding 2rem 1rem)
     (margin 3rem 0))
    (table (border-collapse collapse) (margin 1.5rem 0))
    ("figure > table" (width max-content) (margin 0))
    ((td th) (border (var --border-width) solid (var --border)) (text-align start) (padding 0.5rem))
    (th (background-color (var --accent-bg)) (font-weight bold))
    ("tr:nth-child(even)" (background-color (var --accent-bg)))
    ("table caption" (font-weight bold) (margin-bottom 0.5rem))
    (hr (border none) (height (var --border-width)) (background (var --border)) (margin 1rem auto))
    (mark (padding 2px 5px)
          (border-radius (var --standard-border-radius))
          (background-color (var --marked))
          (color black))
    ("mark a" (color "#0d47a1"))
    ((img video) (max-width 100%) (height auto) (border-radius (var --standard-border-radius)))
    (figure (margin 0) (display block) (overflow-x auto))
    (("figure > img" "figure > picture > img")
     (display block) (margin-inline auto))
    (figcaption
     (position sticky)
     (left 0)
     (text-align center)
     (font-size 0.9rem)
     (color (var --text-light))
     (margin-block 1rem))
    (blockquote
     (margin-inline-start 2rem)
     (margin-inline-end 0)
     (margin-block 2rem)
     (padding 0.4rem 0.8rem)
     (border-inline-start 0.35rem solid (var --accent))
     (color (var --text-light))
     (font-style italic))
    (cite (font-size 0.9rem) (color (var --text-light)) (font-style normal))
    (dt (color (var --text-light)))
    ((code pre "pre span" kbd samp) (font-family (var --code-font)) (color (var --code)))
    (kbd (color (var --preformatted))
         (border (var --border-width) solid (var --preformatted))
         (border-bottom 3px solid (var --preformatted))
         (border-radius (var --standard-border-radius))
         (padding 0.1rem 0.4rem))
    (pre (padding 1rem 1.4rem) (max-width 100%) (overflow auto) (color (var --preformatted)))
    (("pre code" "pre code span") (color (var --text)) (margin 0) (padding 0))
    (:root (scroll-padding-top 35px))
    (.verse
     (margin-inline-start 2rem)
     (margin-inline-end 0)
     (margin-block 2rem)
     (padding 0.4rem 0.8rem)
     (border-inline-start 0.35rem solid (var --accent))
     (color (var --text-light))
     (font-style italic))))

(define site-css
  `((.skip-link
     (position absolute)
     (top -100px)
     (left 0)
     (background "#000")
     (color "#fff")
     (padding 10px 20px)
     (z-index 10001))
    (.skip-link:focus (top 0))
    ("header nav"
     (position fixed)
     (top 0)
     (left 0)
     (right 0)
     (height fit-content)
     (padding 0 0.6em)
     (background (var --bg))
     (box-shadow 0px 4px 3px (rgba 0 0 0 0.1))
     (line-height normal)
     (z-index 10000))
    (("header nav .brand" "header nav .menu" "header nav .burger")
     (float right)
     (position revert))
    ("header nav .brand"
     (font-size x-large)
     (font-weight 700)
     (float left)
     (padding 0 0.6em)
     (max-width 50%)
     (white-space nowrap)
     (color inherit))
    ("header nav .menu > *" (margin-right 1.2em))
    ("header nav .burger" (display none))
    (media "screen and (min-width: 35em)"
           (.align-left
            (float left)
            (margin-right 1.5em)))
    (media "all and (max-width: 60em)"
           ("header nav .burger"
            (display inline-block)
            (cursor pointer)
            (bottom -1000em)
            (margin-top 0.25em))
           (("header nav .burger ~ .menu" "header nav .show:checked ~ .burger")
            (position fixed)
            (min-height 100%)
            (top 0)
            (right 0)
            (bottom -1000em)
            (margin 0)
            (background (var --bg))
            (transition all 0.5s ease)
            (transform none))
           ("header nav .burger ~ .menu" (z-index 11))
           ("header nav .show:checked ~ .burger"
            (color transparent)
            (width 100%)
            (border-radius 0)
            (background (rgba 17 17 17 0.2))
            (transition all 0s ease))
           ("header nav .show ~ .menu"
            (width 70%)
            (max-width 300px)
            (transform-origin center right)
            (transition all 0.25s ease)
            (transform (scaleX 0)))
           ("header nav .show ~ .menu > *"
            (transform (translateX 100%)) (transition all 0s ease 0.5s))
           (("header nav .show:checked ~ .menu > *:nth-child(1)"
             "header nav .show:checked ~ .menu > *:nth-child(2)"
             "header nav .show:checked ~ .menu > *:nth-child(3)"
             "header nav .show:checked ~ .menu > *:nth-child(4)"
             "header nav .show:checked ~ .menu > *:nth-child(5)"
             "header nav .show:checked ~ .menu > *:nth-child(6)")
            (transition all 0.5s (cubic-bezier 0.645 0.045 0.355 1) 0s))
           ("header nav .show:checked ~ .menu" (transform (scaleX 1)))
           ("header nav .show:checked ~ .menu > *"
            (transform (translateX 0)) (transition all 0.5s ease-in-out 0.6s))
           ("header nav .burger ~ .menu > *"
            (display block)
            (margin 0.3em)
            (text-align left)
            (max-width (calc (spaces 100% - 0.6em))))
           ("header nav .burger ~ .menu > a" (padding 0.3em 0.9em)))
    ((.container .title) (width (min 1300px 80%)) (margin 40px auto))
    (.flex (display flex))
    (.content (width 75%))
    (.post-meta
     (display flex)
     (gap 16px)
     (margin-top 8px)
     (margin-bottom 24px)
     (font-size 1.3rem))
    (.sidebar (width 20%) (padding-left 20px))
    (".sidebar .widget nav"
     (margin 1.2rem 0) (display flex) (justify-content space-around) (align-items center))
    (media "only screen and (max-width: 720px)"
           ((.container .title) (width 100%))
           (.container.flex (display block))
           ((".container.flex .content" ".container.flex .sidebar")
            (width unset) (padding unset) (margin 10px)))
    (".widget select" (appearance menulist))
    (.pagination
     (text-align center)
     (margin-bottom 30px))
    (".pagination a" (margin-left 10px) (margin-right 10px))
    (.btn (display inline-block)
          (font-family inherit)
          (font-size inherit)
          (line-height 1)
          (background-image none)
          (border 0))))

(define syntax-css
  `(((.syntax-special .syntax-element)
     (color "#8ac6f2")
     (font-weight bold))
    (".syntax-string" (color "#9c9"))
    ((".syntax-keyword" ".syntax-attribute") (color "#f2777a"))
    (".syntax-comment" (color "#999"))))

(define comments-css
  `((.comment-form (margin-bottom 1.5rem))
    (.comment-item
     (margin-bottom 1rem)
     (padding-left 0.8rem)
     (border-left (var --border-width) solid (var --border)))
    (.comment-body (margin-top 0.3rem) (word-break break-word))
    (.comment-children (margin-left 1rem) (margin-top 0.5rem))
    ((.likes-list .reposts-list) (margin-bottom 0.5rem))
    (.webmentions-list (margin-top 1rem))
    ((.comment-date .webmention-date) (color (var --text-light)))
    (.no-comments (font-style italic))
    ((.comment-header .webmention-date) (font-size 0.85em))
    (.comment-header (margin 3px))
    ((.webmention-send-title .likes-label .reposts-label .webmentions-label) (font-weight bold))
    ((.likes-list .reposts-list .webmentions-list) (font-weight bold))
    (.webmention-send-title (font-size 0.9em) (margin-bottom 0.5rem))
    ((.likes-label .reposts-label) (margin-right 0.4rem))
    (.webmentions-label (display block) (margin-bottom 0.5rem))
    (.interactions-section
     (margin-top 1.5rem)
     (padding-top 1rem)
     (border-top (var --border-width) dashed (var --border))
     (font-size 0.9em))))

(define fonts-css
  `((font-face
     (font-family "\"Zpix\"")
     (-webkit-font-smoothing none)
     (src (commas
           (spaces (url "\"/assets/fonts/Zpix.woff2\"") (format "\"woff2\""))
           (spaces (url "\"/assets/fonts/Zpix.ttf\"") (format "\"truetype\""))))
     (font-weight normal)
     (font-style normal)
     (font-display swap))
    ("[data-font='plain']" (--main-font (var --sans-font)) (--code-font (var --mono-font)))
    ("[data-font='zpix']"
     (--main-font (commas Zpix (var --sans-font))) (--code-font (commas Zpix (var --mono-font))))))

(define theme-386-css
  `((theme "386"
     (self
      (--bg "#000084") (--text "#bbb") (--accent "#ffff99") (--accent-visited "#a8a860"))
     (.nav (background "#000"))
     ((.nav .container .footer (.title code))
      (text-rendering optimizelegibility) (color "#bbb"))
     ("#search"
      (text-rendering optimizelegibility)
      (--pagefind-ui-text "#ccc")
      (--pagefind-ui-font (var --main-font)))
     (.footer
      (margin unset)
      (border unset)
      (padding unset))
     (.widget
      (padding-top 15px)
      (padding-bottom 15px)
      (border-bottom 1px solid "#e0e0e0"))
     (a (color (var --accent)) (text-underline-offset 5px))
     ((.title h1 h2 h3 h4 h5 h6) (font-weight bold) (color "#fff"))
     (h3:before (content "\"[\""))
     (h3:after (content "\"]\""))
     ((.verse blockquote)
      (margin unset)
      (border-left 5px solid "#ccc")
      (font-size 0.9em)
      (background-color "#008000")
      (color "#bbb"))
     (((pre code))
      (padding 0)
      (font-size inherit)
      (color inherit)
      (white-space pre-wrap)
      (background-color transparent))
     (pre
      (background "#000")
      (margin 1em 0)
      (padding 1em 2%)
      (overflow auto)
      (color "#ccc")
      (border none))
     (figcaption (color unset))
     (((.pagination a)) (color "#555"))
     (.btn
      (background-color "#bbb")
      (padding 0 10px)
      (box-shadow 10px 10px 0 "#000")
      (border 0))
     (.btn.disabled (box-shadow none) (pointer-events none))
     ((".syntax-special" ".syntax-element")
      (color "#8ac6f2")
      (font-weight bold))
     (".syntax-string" (color "#9c9"))
     ((".syntax-keyword" ".syntax-attribute") (color "#f2777a"))
     (".syntax-comment" (color "#999"))
     (.comment-item
      (border 1px solid "#4a90e2")
      (padding 10px)
      (margin-bottom 1.5rem)))))

(define theme-frutiger-aero-css
  `((theme "frutiger-aero"
     (self
      (--accent-bg "#e6e9ef")
      (--text "#212121")
      (--text-light "#585858")
      (--accent "#1976d2")
      (--accent-visited "#6783a0"))
     (body
      (background
       (commas
        (url "\"/assets/img/asadal_stock_214.webp\"")
        (linear-gradient
         (spaces to bottom)
         (spaces "#82caff" 0%)
         (spaces "#f0f0f2" 50%)
         (spaces "#7ec850" 100%))))
      (background-attachment fixed)
      (background-size cover)
      (background-position center bottom)
      (min-height 100vh))
     (.container
      (border-radius 10px)
      (outline solid 1px "#000000")
      (box-shadow
       (commas
        (spaces 0px 3px 10px "#000000")
        (spaces inset 0px 0px 0px 1px "#fcfcfc")))
      (background (rgba 240 239 242 70%))
      (padding 5px))
     (.btn
      (border none)
      (outline solid 1px "#757575")
      (box-shadow inset 0px 0px 0px 1px "#fcfcfc")
      (color black)
      (padding 3px)
      (background (rgb 207 207 207))
      (background
       (linear-gradient
        0deg
        (spaces (rgba 207 207 207 1) 0%)
        (spaces (rgba 219 219 219 1) 49%)
        (spaces (rgba 235 235 235 1) 49%)
        (spaces (rgba 252 252 252 1) 100%)))
      (border-radius 3px)
      (padding 3px 12px)
      (text-align center)
      (user-select none))
     (.btn:hover
      (outline solid 1px "#3c7fb1")
      (background (rgb 167 217 245))
      (background
       (linear-gradient
        0deg
        (spaces (rgba 167 217 245 1) 0%)
        (spaces (rgba 188 229 252 1) 49%)
        (spaces (rgba 217 240 252 1) 49%)
        (spaces (rgba 234 246 253 1) 100%))))
     (.btn.disabled
      (cursor not-allowed)
      (outline solid 1px "#999")
      (background "#e0e0e0")
      (background
       (linear-gradient
        0deg
        (spaces "#d0d0d0" 0%)
        (spaces "#e0e0e0" 49%)
        (spaces "#e8e8e8" 49%)
        (spaces "#f0f0f0" 100%)))
      (box-shadow inset 0 0 0 1px "#f5f5f5")
      (color "#888"))
     (.nav
      (background-color "#00000016")
      (backdrop-filter (blur 5px) (saturate 1.5))
      (-webkit-backdrop-filter (blur 5px) (saturate 1.5))
      (box-shadow (commas (spaces 0 0 0 1px "#ffffff50") (spaces 0 0 0 2px "#00000050")))))))

(define main-css
  (append variables-css
          base-css
          navigation-css
          content-css
          site-css
          syntax-css
          comments-css
          fonts-css
          theme-386-css
          theme-frutiger-aero-css))

(call-with-output-string
 (lambda (port) (css-write-stylesheet main-css #f port)))
