#lang racket

(define (main)
  ;;(define file-name "data-practice.txt")
  (define file-name (vector-ref (current-command-line-arguments) 0))
  (define equations (parse-file file-name))
  (define equation-sum (add-valid-equations equations))
  (print equation-sum)
  (newline))

;(define (concatenate-operator n1 n2)
;  (string->number (string-append (number->string n1)
;                                 (number->string n2))))

(define (concatenate-operator n1 n2)
  (+ (* n1 (expt 10 (num-digits n2))) n2))

(define (num-digits n)
  (if (zero? n)
      1
      (+ 1 (inexact->exact (floor (log n 10))))))

(define *operator-list* (list + * concatenate-operator))

(define (add-valid-equations equations)
  (if (null? equations)
      0
      (let ((equation (first equations)))
        (+ (if (possible-equation? equation)
               (first equation)
               0)
           (add-valid-equations (rest equations))))))

(define (possible-equation? equation)
  (let* ((result (first equation))
         (args (second equation))
         (op-combinations (all-combinations *operator-list* (- (length args) 1))))
    (let loop ((op-combs op-combinations))
      (if (null? op-combs)
          #f
          (let ((op-result (calculate-results (first op-combs) args)))
            (or (= op-result result)
                (loop (rest op-combs))))))))

(define (calculate-results procs args)
  (apply-operators procs args))

(define (parse-file file-name)
  (map parse-line (string-split (file->string file-name) "\n")))

(define (parse-line line)
  (let ((both-parts (string-split line ": ")))
    (list (string->number (first both-parts))
          (map string->number (string-split (second both-parts))))))
          
(define (file->string file-name)
  (with-input-from-file file-name
    (lambda ()
      (port->string))))

(define (all-combinations values length)
  (cond
    [(zero? length) '(())]
    [else
     (for*/list ([v values]
                 [rest (all-combinations values (sub1 length))])
       (cons v rest))]))

(define (apply-operators procs lst)
  (if (null? (rest procs))
      ((first procs) (first lst) (second lst))
      (apply-operators
       (rest procs)
       (cons ((first procs) (first lst) (second lst))
             (rest (rest lst))))))
  
(main)
