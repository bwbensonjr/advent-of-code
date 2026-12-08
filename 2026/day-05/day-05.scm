(import (emit base)
        (scheme file)
        (srfi 1)    ; append-map
        (srfi 28)   ; format
        (srfi 152)) ; string-split

(define (printf format-string . format-list)
  (display (apply format format-string format-list)))

(define (permutations lst n)
  (if (= n 0)
      '(())
      (append-map (lambda (x)
                    (map (lambda (p) (cons x p))
                         (permutations lst (- n 1))))
                  lst)))

(define *test-buttons* '("[9]" "[*9]" "[/2]" "[1->9]" "[oct]" "[bksp]"))
(define *test-ops* '((lit 9) (mult 9) (div 2) (subst 1 9) (oct) (bksp)))

(define (parse-button str)
  (let* ((len (string-length str))
         (bare-len (- len 2))
         (bare (substring str 1 (- len 1))))
    (cond
     ((= bare-len 1) `(lit ,(string->number bare)))
     ((char=? (string-ref bare 0) #\*)
      `(mult ,(string->number (substring bare 1 2))))
     ((char=? (string-ref bare 0) #\/)
      `(div ,(string->number (substring bare 1 2))))
     ((string=? bare "oct") '(oct))
     ((string=? bare "bksp") '(bksp))
     (else `(subst ,(string->number (substring bare 0 1))
                   ,(string->number (substring bare 3 4)))))))

(define (digit->char d)
  (integer->char (+ (char->integer #\0) d)))

(define (numeric-subst d from to)
  (let ((str (number->string d))
        (from-ch (digit->char from))
        (to-ch (digit->char to)))
    (string->number
     (string-map (lambda (ch)
                   (if (char=? ch from-ch) to-ch ch)) str))))

(define (execute-op d op)
  (case (car op)
    ((lit) (+ (* d 10) (cadr op)))
    ((mult) (* d (cadr op)))
    ((div) (floor-quotient d (cadr op)))
    ((oct) (string->number (number->string d 8)))
    ((bksp) (floor-quotient d 10))
    ((subst) (numeric-subst d (cadr op) (caddr op)))
    (else (error "Bad operation" op))))
   
(define (execute-ops op-lst)
  (let loop ((op-lst op-lst) (d 0))
    (if (null? op-lst)
        d
        (loop (cdr op-lst) (execute-op d (car op-lst))))))

(define (computed-numbers op-lst k)
  (let ((nums (make-hash-table))
        (perms (permutations op-lst k)))
    (for-each
     (lambda (ops)
       (hash-table-set! nums (execute-ops ops) #t))
     perms)
    (hash-table-keys nums)))

(define (sum-distinct op-lst)
  (apply + (computed-numbers op-lst 3)))

(printf "Should be 4268: ~a~%" (sum-distinct *test-ops*))

(define *largest-input* 1000000000)

;; Read the contents of the file at `path` into a string.
(define (file->string path)
  (call-with-input-file path
    (lambda (p) (read-string *largest-input* p))))

(printf "Part 1: ~a~%"
        (sum-distinct
         (map parse-button
              (string-split (file->string "day-05-data.txt")
                            " "))))

