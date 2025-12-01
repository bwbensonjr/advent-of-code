#lang racket

;; https://adventofcode.com/2024/day/5

;; Part 2
;; For each RULE create a BEFORE and AFTER hash table
;; For each UPDATE create a hash table from before to a list of afters
;; Process each UPDATE checking that it satisfies both BEFORE and AFTER rules

(define (main)
  (define file-name (vector-ref (current-command-line-arguments) 0))
  (define file-str (file->string file-name))
  (define rules-updates (string-split file-str "\n\n"))
  (define rules-list (parse-rules (first rules-updates)))
  (define before-after-rules (index-rules rules-list))
  (define before-rules (first before-after-rules))
  (define after-rules (second before-after-rules))
  (define updates (parse-updates (second rules-updates)))
  (define incorrect (incorrect-updates updates
                                       before-rules
                                       after-rules))
  (define corrected (map (lambda (update)
                           (make-correct update before-rules))
                         incorrect))
  (define middle-sum (apply + (map middle-element corrected)))
  (print middle-sum)
  (newline))

(define (make-correct update before)
  (let* ((num-sizes
          (map (lambda (page-num)
                 (cons page-num
                       (length
                        (before-matches page-num
                                        update
                                        before))))
               update))
         (sorted (sort num-sizes > #:key cdr)))
    (map car sorted)))

(define (before-matches page-num update before)
  (intersection (remove page-num update)
                (hash-ref before page-num '())))

(define (intersection list1 list2)
  (filter (lambda (elem) (member elem list2))
          list1))

(define (incorrect-updates updates before after)
  (if (null? updates)
      '()
      (let ((update (first updates)))
        (if (update-correct? update before after)
            (incorrect-updates (rest updates) before after)
            (cons update (incorrect-updates (rest updates) before after))))))

(define (update-correct? update before after)
  (let ((index (index-update update)))
    (let loop ((page-nums update))
      (if (null? page-nums)
          #t
          (let ((page-num (first page-nums)))
            (if (correct-position? page-num
                                   index
                                   before
                                   after)
                (loop (rest page-nums))
                #f))))))

(define (disjoint? list1 list2)
  (not (for/or ([elem list1])
         (member elem list2))))

(define (correct-position? page-num index before after)
  (let ((page-before (hash-ref before page-num #f))
        (page-after (hash-ref after page-num #f))
        (after-nums (hash-ref index page-num)))
    (and
     (or (not page-before)
         (subset? after-nums page-before))
     (or (not page-after)
         (disjoint? after-nums page-after)))))

(define (file->string file-name)
  (with-input-from-file file-name
    (lambda ()
      (port->string))))

(define (index-rules rule-specs)
  (let ((before-rules (make-hash))
        (after-rules (make-hash)))
    (for-each (lambda (spec)
                (let* ((before (first spec))
                       (after (second spec))
                       (afters (hash-ref before-rules before '()))
                       (befores (hash-ref after-rules after '())))
                  (hash-set! before-rules
                             before
                             (cons after afters))
                  (hash-set! after-rules
                             after
                             (cons before befores))))
              rule-specs)
    (list before-rules after-rules)))

(define (parse-rules rules-str)
  (map (lambda (rule-str)
         (map string->number
              (string-split rule-str "|")))
       (string-split rules-str "\n")))

(define (index-update page-numbers)
  (let ((update (make-hash)))
    (let loop ((nums page-numbers))
      (if (null? nums)
          update
          (begin
            (hash-set! update
                       (first nums)
                       (rest nums))
            (loop (rest nums)))))))

(define (parse-updates updates-str)
  (map (lambda (update-str)
         (map string->number
              (string-split update-str ",")))
       (string-split updates-str "\n")))

(define (middle-element lst)
  (list-ref lst (quotient (length lst) 2)))

(main)
