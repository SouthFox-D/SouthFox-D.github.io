(define-module (tests site)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-11)
  #:use-module (haunt reader)
  #:use-module (haunt site)
  #:use-module (hole site)
  #:use-module (hole reader)
  #:use-module ((hole html) #:select (sxml->html-string))
  #:use-module (srfi srfi-64))


;;;
;;; `site/': site-level macro wiring on top of haunt's `site'.
;;;

(test-begin "site-test")

(test-assert "site without args is a site"
  (site? (site*)))
(test-assert "site with macros is a site"
  (site? (site* #:title "t" #:macros '((rb . "x")))))

(test-equal "site forwards #:title"
  (site-title (site* #:title "t")) "t")
(test-equal "site/ forwards #:domain"
  (site-domain (site* #:domain "d")) "d")
(test-equal "site forwards #:default-metadata"
  (assoc-ref (site-default-metadata (site* #:default-metadata '((lang . "zh-CN"))))
             'lang)
  "zh-CN")

(test-assert "site accepts #:macros without leaking it"
  (and (site? (site* #:title "k" #:domain "d" #:macros '((x . "y"))))
       (not (assq 'macros (site-default-metadata (site* #:macros '((x . "y"))))))))

(test-equal "site-macros stores the table"
  (site-macros (site* #:macros '((rb . "x"))))
  '((rb . "x")))
(test-equal "site-macros defaults to the empty list"
  (site-macros (site*)) '())

(test-assert "explicit readers keep commonmark, replace org reader"
  (let* ((s (site* #:macros '((rb . "x"))
                   #:readers (list fox-commonmark-reader fox-org-mode-reader)))
         (readers (site-readers s)))
    (and (memq fox-commonmark-reader readers)
         (not (memq fox-org-mode-reader readers))
         (every reader? readers)
         (= (length readers) 2))))

(test-assert "default readers installed when #:readers absent"
  (let ((readers (site-readers (site* #:macros '((rb . "x"))))))
    (= (length readers) 2)))

(test-assert "custom make-org-reader passes through"
  (let* ((custom (make-org-reader #:macros '()))
         (s (site* #:readers (list custom))))
    (memq custom (site-readers s))))

(test-equal "plain site has no macro entry"
  (site-macros (site)) '())

(test-end "site-test")
