(import (scheme base)
        (scheme write)
        (scheme file)
        (srfi 1)     ; take
        (srfi 132))  ; list-sort

(define (read-lines path)
  (call-with-input-file path
    (lambda (p)
      (let loop ((acc '()))
        (let ((line (read-line p)))
          (if (eof-object? line)
              (reverse acc)
              (loop (cons line acc))))))))

(define (read-identifiers path)
  (map string->number (read-lines path)))

(define (member-counts lst)
  (let ((ht (make-hash-table)))
    (let loop ((lst lst))
      (if (null? lst)
          ht
          (let* ((val (car lst))
                 (count (hash-table-ref/default ht val 0)))
            (hash-table-set! ht val (+ count 1))
            (loop (cdr lst)))))))

(define (alist-compare proc)
  (lambda (a b)
    (proc (cdr a) (cdr b))))

(define (top-counts lst top-n compare-proc)
  (let* ((counts (hash-table->alist (member-counts lst)))
         (sorted-counts (list-sort compare-proc counts)))
    (map car (take sorted-counts 3))))

(define (top-three-product path)
  (apply * (top-counts (read-identifiers path)
                       3
                       (alist-compare >))))

(define (bottom-three-product path)
  (apply * (top-counts (read-identifiers path)
                       3
                       (alist-compare <))))

(display "Top-three product example: ")
(display (top-three-product "data-example.txt"))
(newline)
(display "Top-three product: ")
(display (top-three-product "data-ids.txt"))
(newline)
(display "Bottom-three product example: ")
(display (bottom-three-product "data-example.txt"))
(newline)
(display "Top-three product: ")
(display (bottom-three-product "data-ids.txt"))
(newline)





  


