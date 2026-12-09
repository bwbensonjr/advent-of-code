(import (emit base)
        (scheme file)
        (srfi 1)     ; append-map
        (srfi 28)    ; format
        (srfi 132)   ; list-sort 
        (srfi 152))  ; string-split 

(define (printf format-string . format-list)
  (display (apply format format-string format-list)))

(define *test-lines*
  '("7-8"
    "6-9,8"
    "1-4,6"
    "5-7,6,2"
    "9-2,4"
    "3-1"
    "8-3"))

(define (line->pairs line)
  (let* ((p (string-split line "-"))
         (n (string->number (car p)))
         (ms (map string->number (string-split (cadr p) ","))))
    (map (lambda (m) (cons n m)) ms)))

(define *test-pairs* (append-map line->pairs *test-lines*))

;; Compute the connectivity of each node in the graph
(define (make-graph pairs)
  (let ((ht (make-hash-table)))
    (let loop ((pairs pairs))
      (if (null? pairs)
          (hash-table->alist ht)
          (let* ((p (car pairs))
                 (n (car p))
                 (m (cdr p))
                 (n-ms (hash-table-ref/default ht n '()))
                 (m-ns (hash-table-ref/default ht m '())))
            (hash-table-set! ht n (cons m n-ms))
            (hash-table-set! ht m (cons n m-ns))
            (loop (cdr pairs)))))))

;; Rather than center-node, find the corners and the
;; node taht is equidistant from all of the corners.
(define (center-node pairs)
  (caar (list-sort (lambda (n m) (> (length n) (length m)))
                   pairs)))

(printf "Should be 6: ~a~%" (center-node (make-graph *test-pairs*)))

;; Read the lines of the file at PATH into a list.
(define (read-lines path)
  (call-with-input-file path
    (lambda (p)
      (let loop ((acc '()))
        (let ((line (read-line p)))
          (if (eof-object? line)
              (reverse acc)
              (loop (cons line acc))))))))

(printf "Part 1: ~a~%"
        (center-node
         (make-graph
          (append-map line->pairs
                      (read-lines "day-06-data.txt")))))
