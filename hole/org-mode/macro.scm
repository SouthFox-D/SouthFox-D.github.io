(define-module (hole org-mode macro)
  #:use-module (srfi srfi-9)
  #:use-module (srfi srfi-13)
  #:export (make-macro-context
            macro-lookup
            macro-ctx-push
            parse-macro-call
            expand-template))

(define-record-type <macro-ctx>
  (%make-macro-ctx table stack depth)
  macro-ctx?
  (table macro-ctx-table)
  (stack macro-ctx-stack)
  (depth macro-ctx-depth))

(define %macro-max-depth 100)

(define (macro-key->string key)
  (string-downcase
   (if (symbol? key) (symbol->string key) key)))

(define (make-macro-context table)
  (%make-macro-ctx
   (map (lambda (entry)
          (cons (macro-key->string (car entry)) (cdr entry)))
        table)
   '()
   0))

(define (macro-lookup ctx name)
  (assoc-ref (macro-ctx-table ctx) (string-downcase name)))

(define (macro-ctx-push ctx name args)
  (let ((depth (+ 1 (macro-ctx-depth ctx))))
    (when (> depth %macro-max-depth)
      (error "Org macro expansion too deep (circular?)" name))
    (let ((signature (cons (string-downcase name) args)))
      (when (member signature (macro-ctx-stack ctx))
        (error "Circular Org macro expansion" name))
      (%make-macro-ctx (macro-ctx-table ctx)
                       (cons signature (macro-ctx-stack ctx))
                       depth))))

(define (macro-name-char? ch)
  (or (char-alphabetic? ch)
      (char-numeric? ch)
      (memv ch '(#\- #\_))))

(define (split-macro-args str)
  (let ((len (string-length str)))
    (let loop ((i 0) (cur '()) (parts '()))
      (cond
       ((>= i len)
        (reverse (cons (list->string (reverse cur)) parts)))
       ((and (char=? (string-ref str i) #\\)
             (< (+ i 1) len)
             (char=? (string-ref str (+ i 1)) #\,))
        (loop (+ i 2) (cons #\, cur) parts))
       ((char=? (string-ref str i) #\,)
        (loop (+ i 1) '() (cons (list->string (reverse cur)) parts)))
       (else
        (loop (+ i 1) (cons (string-ref str i) cur) parts))))))

(define (macro-whitespace? ch)
  (memv ch '(#\space #\tab #\newline #\return)))

(define (normalize-macro-arg arg)
  (let ((len (string-length arg)))
    (let collapse ((i 0) (acc '()) (prev-ws? #f))
      (cond
       ((>= i len)
        (string-trim-both (list->string (reverse acc))))
       ((macro-whitespace? (string-ref arg i))
        (collapse (+ i 1)
                  (if prev-ws? acc (cons #\space acc))
                  #t))
       (else
        (collapse (+ i 1) (cons (string-ref arg i) acc) #f))))))

(define (normalize-macro-args args)
  (map normalize-macro-arg args))

(define (scan-macro-args str start name)
  (let ((len (string-length str)))
    (let loop ((k start))
      (cond
       ((> k (- len 4))
        (values #f #f #f))
       ((and (char=? (string-ref str k) #\))
             (char=? (string-ref str (+ k 1)) #\})
             (char=? (string-ref str (+ k 2)) #\})
             (char=? (string-ref str (+ k 3)) #\}))
        (values name
                (normalize-macro-args
                 (split-macro-args (substring str start k)))
                (+ k 4)))
       (else (loop (+ k 1)))))))

(define (parse-macro-call str pos)
  (let ((len (string-length str)))
    (define (braces? i)
      (and (< (+ i 2) len)
           (char=? (string-ref str i) #\{)
           (char=? (string-ref str (+ i 1)) #\{)
           (char=? (string-ref str (+ i 2)) #\{)))
    (if (and (braces? pos)
             (< (+ pos 3) len)
             (char-alphabetic? (string-ref str (+ pos 3))))
        (let scan-name ((i (+ pos 4)))
          (if (and (< i len) (macro-name-char? (string-ref str i)))
              (scan-name (+ i 1))
              (let ((name (substring str (+ pos 3) i)))
                (let skip ((j i))
                  (cond
                   ((and (< j len)
                         (memv (string-ref str j) '(#\space #\tab)))
                    (skip (+ j 1)))
                   ;; `{{{name}}}'
                   ((and (< (+ j 2) len)
                         (char=? (string-ref str j) #\})
                         (char=? (string-ref str (+ j 1)) #\})
                         (char=? (string-ref str (+ j 2)) #\}))
                    (values name '() (+ j 3)))
                   ;; `{{{name(args)}}}'
                   ((and (< j len) (char=? (string-ref str j) #\())
                    (scan-macro-args str (+ j 1) name))
                   (else (values #f #f #f)))))))
        (values #f #f #f))))

(define (expand-template template args)
  (let ((len (string-length template)))
    (let loop ((i 0) (parts '()))
      (cond
       ((>= i len)
        (apply string-append (reverse parts)))
       ((char=? (string-ref template i) #\$)
        (let scan-num ((j (+ i 1)))
          (cond
           ((and (< j len) (char-numeric? (string-ref template j)))
            (scan-num (+ j 1)))
           ((= j (+ i 1))
            ;; `$' not followed by digits: literal
            (loop (+ i 1) (cons "$" parts)))
           (else
            (let* ((n (string->number (substring template (+ i 1) j)))
                   (val (if (and (> n 0) (<= n (length args)))
                            (list-ref args (- n 1))
                            "")))
              (loop j (cons val parts)))))))
       (else
        (let scan-text ((j i))
          (if (or (>= j len) (char=? (string-ref template j) #\$))
              (loop j (cons (substring template i j) parts))
              (scan-text (+ j 1)))))))))
