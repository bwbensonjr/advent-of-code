(import (scheme base)
        (scheme file))

(define *largest-input* 1000000000)

(define (file->string path)
  (call-with-input-file path
    (lambda (p) (read-string *largest-input* p))))

(define (make-string-index str)
  (let ((n (string-length str))
        (ht (make-hash-table)))
    (let loop ((i 0))
      (if (= i n)
          ht
          (let ((ch (string-ref str i)))
            (hash-table-set! ht ch i)
            (loop (+ i 1)))))))

(define *waypoint-pattern-1* "roygbv")

(define (distance-to-waypoint current next pattern)
  (let* ((current-index (string-index pattern current))
