;; Copyright (C) 2015, 2016  Erik Edrosa <erik.edrosa@gmail.com>
;;
;; This file is part of guile-commonmark
;;
;; guile-commonmark is free software: you can redistribute it and/or
;; modify it under the terms of the GNU Lesser General Public License
;; as published by the Free Software Foundation, either version 3 of
;; the License, or (at your option) any later version.
;;
;; guile-commonmark is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU Lesser General Public License for more details.
;;
;; You should have received a copy of the GNU Lesser General Public License
;; along with guile-commonmark.  If not, see <http://www.gnu.org/licenses/>.

(define-module (hole org-mode inlines)
  #:use-module (ice-9 regex)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-11)
  #:use-module (commonmark common)
  #:use-module (hole org-mode macro)
  #:use-module (hole org-mode node)
  #:export (org-mode/parse-inlines))

(define re-ticks (make-regexp "=+"))
(define re-start-org-link (make-regexp "^\\[\\[+"))
(define re-org-link (make-regexp "\\]\\]+"))
(define re-org-link-split (make-regexp "(.*)\\]\\[(.*)"))

(define re-start-org-footnotes-link (make-regexp "^\\[fn\\:+"))
(define re-end-org-footnotes-link (make-regexp "\\]+"))

(define dispatch-chars
  (list #\= #\* #\_ #\\ #\newline #\[ #\& #\/ #\+ #\@ #\{ #\~))

(define re-main
  (make-regexp
   (string-append "^[^" (list->string (delete #\~ dispatch-chars)) "]+")))

(define (end-ticks? text)
  (regexp-exec re-ticks (text-value text) (text-position text)))

(define (start-org-link? text)
  (regexp-exec re-start-org-link (text-value text) (text-position text)))

(define (end-org-link? text)
  (regexp-exec re-org-link (text-value text) (text-position text)))

(define (start-org-footnodes-link? text)
  (regexp-exec re-start-org-footnotes-link (text-value text) (text-position text)))

(define (end-org-footnodes-link? text)
  (regexp-exec re-end-org-footnotes-link (text-value text) (text-position text)))

(define (normal-text? text)
  (regexp-exec re-main (text-value text) (text-position text)))

(define (entity-or-numeric? text)
  (regexp-exec re-entity-or-numeric (text-value text) (text-position text)))

(define (match-length match)
  (string-length (match:substring match 0)))

(define (make-text text position)
  (cons text position))

(define (text-value text)
  (car text))

(define (text-position text)
  (cdr text))

(define (text-move text position)
  (make-text (text-value text) position))

(define (text-advance text increment)
  (make-text (text-value text) (+ (text-position text) increment)))

(define (text-advance-skip text char-pred)
  (make-text (text-value text) (or (string-skip (text-value text) char-pred (text-position text))
                                   (text-position text))))

(define (text-substring text start end)
  (substring (text-value text) start end))

(define (text-char text)
  (string-ref (text-value text) (text-position text)))

(define (text-end? text)
  (>= (text-position text) (string-length (text-value text))))

;; Node -> Node
;; parses the inline text of paragraphs, headings and captions;
;; MACRO-TABLE is the site-level Org macro alist (see (hole org-mode
;; macro)) used to expand `{{{name(args)}}}' references during inline
;; parsing.
(define* (org-mode/parse-inlines node #:key (macro-table '()))
  (let* ((macro-ctx (make-macro-context macro-table))
         (scan (make-inline-scanner macro-ctx)))
    (define (parse-inline node)
      (let ((text (last-child (last-child node))))
        (make-node (node-type node) (node-data node)
                   (scan-top scan (make-text text 0)))))
    (define (parse-inner node)
      (cond ((not (node? node)) node)
            ((or (paragraph-node? node) (heading-node? node))
             (parse-inline node))
            ((attr-node? node)
             (let* ((attr-node (parse-inline node))
                    (caption-attr (assoc-ref (node-data attr-node) 'caption-text)))
               (if caption-attr
                   (make-node (node-type (last-child attr-node))
                              (append (node-data (last-child attr-node))
                                      (assoc-set!
                                       (node-data attr-node)
                                       'caption-text
                                       (parse-inline
                                        (make-paragraph-node caption-attr))))
                              (list (last-child (last-child attr-node))))
                   (make-node (node-type (last-child attr-node))
                              (append (node-data (last-child attr-node))
                                      (node-data attr-node))
                              (list (last-child (last-child attr-node)))))))
            (else (make-node (node-type node) (node-data node) (map parse-inner (node-children node))))))
    (parse-inner node)))

(define (scan-top scan text)
  (let ((nodes (scan text '())))
    (if (and (not (null? nodes)) (text-node? (car nodes)))
        (remove-trailing-space nodes)
        nodes)))

(define (char->literal ch)
  (make-text-node (string ch)))

(define (ascii-punctuation-characters? ch)
  (define ascii-punc-set (string->char-set ascii-punctuation-characters))
  (char-set-contains? ascii-punc-set ch))

(define* (blank-trailing-space? node #:optional (offset 1))
  (let ((str (last-child node)))
    (and (<= offset (string-length str))
         (case (string-ref str (- (string-length str) offset))
           ((#\space) #t)
           (else #f)))))

(define (remove-trailing-space nodes)
  (let* ((str (last-child (car nodes)))
         (new-str (string-trim-right str #\space)))
    (if (> (string-length new-str) 0)
        (cons (make-text-node new-str) (cdr nodes))
        (cdr nodes))))

(define (make-inline-scanner macro-ctx)
  (define (scan text nodes)
    (if (text-end? text)
        nodes
        (case (text-char text)
          ((#\newline) (parse-newline text nodes))
          ((#\\) (parse-backslash text nodes))
          ((#\= #\* #\~ #\_ #\+ #\/)
           (parse-object parse-symmetric-span text nodes))
          ((#\{) (parse-macro-branch text nodes))
          ((#\[) (parse-object parse-org-link text nodes))
          ((#\&) (parse-object parse-entity text nodes))
          ((#\@) (parse-object parse-snippet text nodes))
          (else (parse-normal-text text nodes)))))

  (define (parse-object parser text nodes)
    (let-values (((pos node) (parser text)))
      (scan (text-move text pos) (cons node nodes))))

  (define (parse-normal-text text nodes)
    (let ((normal-text (normal-text? text)))
      (scan (text-move text (match:end normal-text 0))
            (cons (make-text-node (match:substring normal-text 0)) nodes))))

  (define (parse-newline text nodes)
    (let ((new-text (text-advance-skip (text-advance text 1) #\space)))
      (if (and (not (null? nodes)) (text-node? (car nodes)) (blank-trailing-space? (car nodes)))
          (scan new-text
                (cons (if (blank-trailing-space? (car nodes) 2)
                          (make-hardbreak-node)
                          (make-softbreak-node))
                      (remove-trailing-space nodes)))
          (scan new-text
                (cons (make-softbreak-node) nodes)))))

  (define (parse-backslash text nodes)
    (let* ((next-ch-text (text-advance text 1))
           (next-ch (and (not (text-end? next-ch-text)) (text-char next-ch-text))))
      (cond ((eq? next-ch #\newline)
             (scan (text-advance-skip (text-advance next-ch-text 1) #\space)
                   (cons (make-hardbreak-node) nodes)))
            ((and next-ch (ascii-punctuation-characters? next-ch))
             (scan (text-advance next-ch-text 1)
                   (cons (make-text-node (string next-ch)) nodes)))
            (else (scan next-ch-text (cons (char->literal #\\) nodes))))))

  (define (parse-macro-branch text nodes)
    (let-values (((name args end) (parse-macro-call (text-value text)
                                                    (text-position text))))
      (if (not name)
          (scan (text-advance text 1) (cons (char->literal #\{) nodes))
          (let ((template (macro-lookup macro-ctx name)))
            (cond ((not template)
                   (error "Undefined Org macro" name))
                  (else
                   (let* ((frag-ctx (macro-ctx-push macro-ctx name args))
                          (fragment (expand-template template args))
                          (pre-char (if (zero? (text-position text))
                                        #\space
                                        (string-ref (text-value text)
                                                    (- (text-position text) 1))))
                          (frag-scan (make-inline-scanner frag-ctx))
                          (frag-nodes (frag-scan (make-text (string-append (string pre-char) fragment) 1)
                                                 '())))
                     (scan (text-move text end)
                           (append frag-nodes nodes)))))))))

  scan)

(define (parse-org-link text)
  (define image-suffixes
    '("png" "jpeg" "jpg" "gif" "svg" "webp"))
  (let ((start-ticks (start-org-link? text)))
    (if (not start-ticks)
        (let ((start-footnotes-ticks (start-org-footnodes-link? text)))
          (if (not start-footnotes-ticks)
              (values (+ 1 (text-position text)) (make-text-node "["))
              (begin
                (let loop ((end-footnotes-ticks (end-org-footnodes-link? (text-move text (match:end start-footnotes-ticks 0)))))
                  (cond ((not end-footnotes-ticks)
                         (values (match:end start-footnotes-ticks 0)
                                 (make-text-node (match:substring start-footnotes-ticks 0))))
                        (else
                         (let* ((link-content (text-substring
                                               text
                                               (match:end start-footnotes-ticks 0)
                                               (match:start end-footnotes-ticks 0)))
                                (definition? (= 0 (text-position text))))
                           (values (match:end end-footnotes-ticks 0)
                                   (make-link-node
                                    (list (make-text-node link-content))
                                    (if definition?
                                        (string-append "#" link-content "r")
                                        (string-append "#" link-content))
                                    #f
                                    #:id (if definition?
                                             link-content
                                             (string-append link-content "r"))
                                    #:is-sup? #t
                                    #:footnote-definition? definition?)))))))))
        (begin
          (let loop ((end-ticks (end-org-link? (text-move text (match:end start-ticks 0)))))
            (cond ((not end-ticks)
                   (values (match:end start-ticks 0)
                           (make-text-node (match:substring start-ticks 0))))
                  ((= (match-length start-ticks) (match-length end-ticks))
                   (let* ((link-content (text-substring text (match:end start-ticks 0)
                                                        (match:start end-ticks 0)))
                          (link-match (regexp-exec re-org-link-split link-content 0)))
                     (if link-match
                         (values (match:end end-ticks 0)
                                 (make-link-node
                                  (list (make-text-node (match:substring link-match 2)))
                                  (match:substring link-match 1) #t
                                  #:is-image? (any (lambda (suffix)
                                                     (string-suffix? suffix (match:substring link-match 1)))
                                                      image-suffixes)))
                         (values (match:end end-ticks 0)
                                 (make-link-node
                                  (list (make-text-node link-content))
                                  link-content #f
                                  #:is-image? (any (lambda (suffix)
                                                     (string-suffix? suffix link-content))
                                                   image-suffixes))))))
                  (else (loop (end-ticks? (text-move text (match:end end-ticks 0)))))))))))

(define (parse-entity text)
  (let ((entity-match (entity-or-numeric? text)))
    (if entity-match
        (let ((str (entity->string (match:substring entity-match 1))))
          (if str
              (values (match:end entity-match 0) (make-text-node str))
              (values (+ (text-position text) 1) (char->literal #\&))))
        (values (+ (text-position text) 1) (char->literal #\&)))))

(define re-snippet-backend (make-regexp "^[-A-Za-z0-9]+"))

(define (scan-snippet-value val value-start)
  (let scan ((i value-start)
             (parts '())
             (chunk-start value-start))
    (cond ((>= i (string-length val)) (values #f #f))
          ((and (char=? (string-ref val i) #\\)
                (< (+ i 1) (string-length val))
                (char=? (string-ref val (+ i 1)) #\@))
           ;; `\@' stands for a literal `@' inside the value
           (scan (+ i 2)
                 (cons "@" (cons (substring val chunk-start i) parts))
                 (+ i 2)))
          ((and (char=? (string-ref val i) #\@)
                (< (+ i 1) (string-length val))
                (char=? (string-ref val (+ i 1)) #\@))
           ;; unescaped `@@' closes the snippet
           (values i
                   (apply string-append
                          (reverse (cons (substring val chunk-start i)
                                         parts)))))
          (else (scan (+ i 1) parts chunk-start)))))

(define (parse-snippet text)
  (let* ((val (text-value text))
         (pos (text-position text))
         (len (string-length val))
         ;; the snippet opener is `@@'; a lone `@' is literal text
         (double-@? (and (< (+ pos 1) len)
                         (char=? (string-ref val (+ pos 1)) #\@)))
         (backend-pos (+ pos 2))
         (backend-match (and double-@?
                             (< backend-pos len)
                             (regexp-exec re-snippet-backend val backend-pos))))
    (if (not backend-match)
        (values (+ pos 1) (char->literal #\@))
        (let* ((backend (match:substring backend-match 0))
               (colon-pos (match:end backend-match 0)))
          (if (and (< colon-pos len)
                   (char=? (string-ref val colon-pos) #\:))
              (let-values (((end value)
                            (scan-snippet-value val (+ colon-pos 1))))
                (if end
                    (values (+ end 2)
                            (make-export-snippet-node backend value))
                    (values (+ pos 1) (char->literal #\@))))
              (values (+ pos 1) (char->literal #\@)))))))

(define (org-emphasis-pre-char? ch)
  (or (char-whitespace? ch)
      (string-index "-( {'\"" ch)))

(define (org-emphasis-post-char? ch)
  (or (char-whitespace? ch)
      (string-index "-),:;'\"? " ch)))

(define (at-line-start? text)
  (= (text-position text) 0))

(define (at-line-end? text pos)
  (>= pos (string-length (text-value text))))

(define (marker->node-type ch)
  (case ch
    ((#\*) 'strong)
    ((#\/) 'em)
    ((#\=) 'code)
    ((#\~) 'code)
    ((#\_) 'underline)
    ((#\+) 'delete)
    (else 'text)))

(define (parse-symmetric-span text)
  (let* ((val (text-value text))
         (pos (text-position text))
         (ch (text-char text))
         (pre-pos (- pos 1)))
    (if (and (not (at-line-start? text))
             (not (org-emphasis-pre-char? (string-ref val pre-pos))))
        (values (+ pos 1) (char->literal ch))
        (let* ((span-end (string-skip val ch pos))
               (count (- (or span-end (string-length val)) pos))
               (content-start (or span-end (string-length val))))
          (if (and (< content-start (string-length val))
                   (char-whitespace? (string-ref val content-start)))
              (values (+ pos 1) (char->literal ch))
              (let loop ((search-pos content-start))
                (let ((end-match (string-index val ch search-pos)))
                  (cond
                   ((not end-match)
                    ;; no closer anywhere: the opener is literal text
                    (values (+ pos 1) (char->literal ch)))
                   (else
                    (let* ((this-end (string-skip val ch end-match))
                           (this-count (- (or this-end (string-length val)) end-match))
                           (post-char-pos (or this-end (string-length val))))
                      (if (= count this-count)
                          (let ((char-before-end (string-ref val (- end-match 1))))
                            (if (and (not (char-whitespace? char-before-end))
                                     (or (at-line-end? text post-char-pos)
                                         (org-emphasis-post-char? (string-ref val post-char-pos))))
                                (values post-char-pos
                                        (make-emphasis-node
                                         (list (make-text-node (substring val content-start end-match)))
                                         (marker->node-type ch) ))
                                (loop post-char-pos)))
                          (loop (or this-end (string-length val))))))))))))))
