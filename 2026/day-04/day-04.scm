(import (emit base)
        (scheme file)
        (srfi 1)    ; split-at, every, iota
        (srfi 28))  ; format

(define (printf format-string . format-list)
  (display (apply format format-string format-list)))

(define *test-patterns*
  (map string->list '("rgbrgbrgbr"
                      "?rv"
                      "o??v???y"
                      "??bg?v??"
                      "??b?????"
                      "???")))

(define (print-pattern pattern k)
  (if (< (length pattern) k)
      (if (not (null? pattern))
          (printf "~a~%" pattern))
      (let-values (((fst rst) (split-at pattern k)))
        (printf "~a~%" fst)
        (print-pattern rst k))))

(define (pattern->vectors pattern k)
  (let* ((n (length pattern))
         (pad (- k (modulo n k)))
         (padded (append pattern (make-list pad #\?))))
    (let loop ((padded padded))
      (if (null? padded)
          '()
          (let-values (((fst rst) (split-at padded k)))
            (cons (list->vector fst) (loop rst)))))))

(define (column-valid? vals)
  (let loop ((vals vals) (col-ch #\?))
    (if (null? vals)
        #t
        (let ((ch (car vals)))
          (cond
           ((char=? ch #\?) (loop (cdr vals) col-ch))
           ((char=? col-ch #\?) (loop (cdr vals) ch))
           ((char=? col-ch ch) (loop (cdr vals) col-ch))
           (else #f))))))

(define (get-column vecs i)
  (map (lambda (v) (vector-ref v i)) vecs))

(define (vectors-valid? vecs k)
  (every (lambda (i)
           (column-valid? (get-column vecs i)))
         (iota k)))

(define (min-k pattern)
  (let loop ((k 1))
    (if (vectors-valid? (pattern->vectors pattern k) k)
        k
        (loop (+ k 1)))))

(define (total-k patterns)
  (apply + (map min-k patterns)))

(printf "Should be 16: ~a~%" (total-k *test-patterns*))

;; Read the lines of the file at PATH into a list.
(define (read-lines path)
  (call-with-input-file path
    (lambda (p)
      (let loop ((acc '()))
        (let ((line (read-line p)))
          (if (eof-object? line)
              (reverse acc)
              (loop (cons line acc))))))))

(define *patterns* (map string->list (read-lines "day-04-data.txt")))
(printf "Total k: ~a~%" (total-k *patterns*))

(define *test-pattern-string*
  "rro??\n?g\n?g???\n??r?????\n??g?\n??\nyy?v?o\n???v\nb?g??\n?y??v?or\n????r?o\n??\n?????\n?r??v?r")

(define (string->pattern str)
  (remove (lambda (ch) (char=? ch #\newline))
          (string->list str)))

(define *largest-input* 1000000000)

;; Read the contents of the file at `path` into a string.
(define (file->string path)
  (call-with-input-file path
    (lambda (p) (read-string *largest-input* p))))

(printf "Should be 16: ~a~%" (min-k (string->pattern *test-pattern-string*)))
(printf "Part 2: ~a~%" (min-k (string->pattern (file->string "day-04-data.txt"))))



