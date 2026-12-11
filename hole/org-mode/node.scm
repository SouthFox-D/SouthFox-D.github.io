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

(define-module (hole org-mode node)
  #:use-module (ice-9 regex)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-9)
  #:use-module (srfi srfi-26)
  #:export (make-node
            node?
            node-type
            node-children
            node-data
            node-get-data
            node-add-data
            node-closed?
            no-children?
            make-document-node
            document-node?
            make-thematic-break-node
            thematic-break-node?
            make-paragraph-node
            paragraph-node?
            make-block-quote-node
            block-quote-node?
            make-code-block-node
            code-block-node?
            make-src-node
            src-node?
            make-pre-node
            pre-node?
            make-verse-node
            verse-node?
            make-details-node
            details-node?
            make-summary-node
            summary-node?
            make-attr-node
            attr-node?
            make-caption-node
            caption-node?
            make-list-node
            list-node?
            make-item-node
            item-node?
            make-heading-node
            heading-node?
            make-text-node
            join-text-nodes
            add-text
            text-node?
            make-softbreak-node
            softbreak-node?
            make-hardbreak-node
            hardbreak-node?
            make-blank-node
            blank-node?
            make-code-span-node
            code-span-node?
            make-emphasis-node
            emphasis-node?
            make-link-node
            link-node?
            make-image-node
            image-node?
            make-export-snippet-node
            export-snippet-node?
            child-closed?
            close-node
            last-child
            rest-children
            add-child-node
            replace-last-child
            remove-last-child
            open-descendant?
            prev-node?
            prev-node-closed?
            print-node))

;; Node-Type is one of:
;; - 'document
;; - 'thematic-break
;; - 'paragraph
;; - 'block-quote
;; - 'code-block
;; - 'src
;; - 'attr-keyword
;; - 'list
;; - 'item
;; - 'heading
;; - 'text
;; - 'softbreak
;; - 'hardbreak
;; - 'blank
;; - 'code-span
;; - 'emphasis
;; - 'link
;; interp. The type of CommonMark block node

;; Node is (make-node Node-Type Node-Data (listof Node))
;; interp. a node to represent a CommonMark document
(define* (make-node type #:optional data (children '()))
  (cons* type (or data '((closed . #f))) children))

(define (node? node)
  (pair? node))

(define (node-type node)
  (car node))

(define (node-data node)
  (cadr node))

(define (node-children node)
  (cddr node))

(define (node-get-data node key)
  (assq-ref (node-data node) key))

(define (node-add-data node key value)
  (make-node (node-type node)
             (acons key value (node-data node))
             (node-children node)))

(define (node-closed? node)
  (node-get-data node 'closed))


;; (listof Node) -> Boolean
;; returns true if the n has no children
(define (no-children? n)
  (null? (node-children n)))

;; Node Node-Type -> Boolean
(define (node-type? n t)
  (and (node? n) (eq? (node-type n) t)))


;; Document node
;; A document node is the root of a commonmark document
(define (make-document-node)
  (make-node 'document))

;; Node -> Boolean
(define (document-node? n)
  (node-type? n 'document))

;; Thematic-Break node
;; A thematic-break node represents a horizontal rule in a commonmark document
(define (make-thematic-break-node)
  (make-node 'thematic-break '((closed . #t))))

;; Node -> Boolean
(define (thematic-break-node? n)
  (node-type? n 'thematic-break))

;; Paragraph node
;; A paragraph node represents a paragraph in a commonmark document
;; with text nodes as children
;; String -> Node
(define (make-paragraph-node text)
  (make-node 'paragraph #f (list (make-text-node (string-trim text)))))

;; Node -> Boolean
(define (paragraph-node? n)
  (node-type? n 'paragraph))

;; Block quote node
;; A block quote node represents a block quote in a commonmark document
;; which contains other nodes as children
;; Node -> Node
(define (make-block-quote-node data)
  (make-node 'block-quote data '()))

;; Node -> Boolean
(define (block-quote-node? n)
  (node-type? n 'block-quote))

;; Code block node
;; represents a code block which contains string as children
;; String -> Node
(define (make-code-block-node line)
  (make-node 'code-block #f (list line)))

;; Node -> Boolean
(define (code-block-node? n)
  (node-type? n 'code-block))

;; Src code node
;; represents a #+begin_src block which contains an info-string
;; (language name) and raw code as a single joined text child
;; Data -> Node
(define (make-src-node data)
  (make-node 'src data '()))

;; Node -> Boolean
(define (src-node? n)
  (node-type? n 'src))

(define (make-pre-node data)
  (make-node 'pre data '()))

;; Node -> Boolean
(define (pre-node? n)
  (node-type? n 'pre))

(define (make-verse-node data)
  (make-node 'verse data '()))

;; Node -> Boolean
(define (verse-node? n)
  (node-type? n 'verse))

(define (make-details-node data)
  (make-node 'details data '()))

(define (details-node? n)
  (node-type? n 'details))

(define (make-summary-node data)
  (make-node 'summary data '()))

(define (summary-node? n)
  (node-type? n 'summary))

(define (make-attr-node data)
  (make-node 'attr data '()))

(define (attr-node? n)
  (node-type? n 'attr))

(define (make-caption-node data)
  (make-node 'caption data '()))

(define (caption-node? n)
  (node-type? n 'caption))

;; List node
;; represents a list which only contains item nodes
;; Node Data -> Node 
(define (make-list-node item data)
  (make-node 'list data (list item)))

;; Node-> Boolean
(define (list-node? n)
  (node-type? n 'list))

;; Item node
;; represents a item which can only be in a list
;; Node -> Node
(define (make-item-node node padding)
  (make-node 'item `((padding . ,padding))
             (if (or (not node) (blank-node? node))
                 '()
                 (list node))))

;; Node -> Boolean
(define (item-node? n)
  (node-type? n 'item))


;; Level is an Integer [1-6]
;; Heading node
;; represents either a atx heading or setext heading
;; String Level -> Node
(define (make-heading-node text level)
  (make-node 'heading
             `((level . ,level)
               (closed . #t))
             (list (make-text-node (string-trim-both text))) ))

;; Node -> Boolean
(define (heading-node? n)
  (node-type? n 'heading))

;; Text node
;; String Boolean -> Node
(define (make-text-node text)
  (make-node 'text '((closed . #t)) (list text)))

(define (join-text-nodes tn1 tn2)
  (make-node 'text
             '((closed . #t))
             (append (node-children tn2) (node-children tn1))))

(define (add-text tn text)
  (make-node 'text
             '((closed . #t))
             (cons (string-trim text) (node-children tn))))

(define (text-node? n)
  (node-type? n 'text))

;; Softbreak node
(define (make-softbreak-node)
  (make-node 'softbreak '((closed . #t))))

(define (softbreak-node? n)
  (node-type? n 'softbreak))

;; Hardbreak node
(define (make-hardbreak-node)
  (make-node 'hardbreak '((closed . #t))))

(define (hardbreak-node? n)
  (node-type? n 'hardbreak))

;; Blank node
(define (make-blank-node)
  (make-node 'blank '((closed . #t))))

(define (blank-node? n)
  (node-type? n 'blank))

;; Code span node
(define (make-code-span-node text)
  (define (collapse-spaces)
    (regexp-substitute/global #f "[ \t\n]+" text 'pre " " 'post))
  (make-node 'code-span #f (list (string-trim-both (collapse-spaces)))))

(define (code-span-node? node)
  (node-type? node 'code-span))

;; Emphasis node
(define (make-emphasis-node nodes type)
  (make-node 'emphasis `((type . ,type)) nodes))

(define (emphasis-node? node)
  (node-type? node 'emphasis))

;; Link node
(define* (make-link-node nodes destination descirpt #:key id is-sup? is-image? footnote-definition?)
  (make-node 'link `((destination . ,destination)
                     (descirpt . ,descirpt)
                     (id . ,id)
                     (is-sup? . ,is-sup?)
                     (is-image? . ,is-image?)
                     (footnote-definition? . ,footnote-definition?))
             nodes))

(define (link-node? node)
  (node-type? node 'link))

(define (make-image-node nodes destination title)
  (make-node 'image `((destination . ,destination)
                      (title . ,title)) nodes))

(define (image-node? node)
  (node-type? node 'image))

;; Export snippet node
;; an Org export snippet, `@@backend:value@@', for example
;; `@@html:<b>text</b>@@'
;; String String -> Node
(define (make-export-snippet-node backend value)
  (make-node 'export-snippet `((backend . ,backend)
                               (value . ,value)) '()))

(define (export-snippet-node? node)
  (node-type? node 'export-snippet))

(define (child-closed? n)
  (node-closed? (last-child n)))

;; Node -> Node
;; closes the node without changing any of the other properties
(define (close-node n)
  (node-add-data n 'closed #t))

(define (last-child n)
  (car (node-children n)))

(define (rest-children n)
  (cdr (node-children n)))

(define (add-child-node node child)
  (make-node (node-type node)
             (node-data node)
             (cons child (node-children node))))

(define (replace-last-child node new-child)
  (make-node (node-type node)
             (node-data node)
             (cons new-child (rest-children node))))

(define (remove-last-child node)
  (make-node (node-type node)
             (node-data node)
             (rest-children node)))

(define (fold-node f n)
  (cond ((not (node? n)) n)
        (else (f (make-node (node-type n)
                            (node-data n)
                            (fold (cut cons (fold-node f <>) <>)
                                  '()
                                  (node-children n)))))))

(define (open-descendant? node node-type)
  (cond ((not (node? node)) #f)
        ((and (node-type? node node-type) (not (node-closed? node)))
         #t)
        ((no-children? node) #f)
        (else (open-descendant? (last-child node) node-type))))

(define (prev-node? node node-type)
  (let loop ((count 1)
             (children (node-children node)))
    (cond ((null? children) #f)
          ((= count 0) (node-type? (car children) node-type))
          (else (loop (- count 1) (cdr children))))))

(define (prev-node-closed? node)
  (let loop ((count 1)
             (children (node-children node)))
    (cond ((null? children) #f)
          ((= count 0) (node-closed? (car children)))
          (else (loop (- count 1) (cdr children))))))

(define (print-node n)
  (define (inner n d)
    (cond ((null? n) #f)
          ((string? n)
           (display "\"")
           (display n)
           (display "\""))
          ((text-node? n)
           (add-depth d) 
           (display (node-children n))) 
          (else
           (add-depth d)
           (display (node-type n))
           (display (node-data n))
           (map (lambda (n) 
                  (newline)
                  (inner n (+ d 1))) (node-children n)))))
  (inner n 0)
  (newline))

(define (add-depth d)
  (when (> d 0)
    (display "   ")
    (add-depth (- d 1))))
