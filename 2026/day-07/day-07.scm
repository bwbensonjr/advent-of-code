(import (emit base)
        (emit write)  ; set-record-type-writer!
        (scheme file) ; call-with-input-file
        (srfi 1)      ; first, second, ...
        (srfi 28)     ; format
        (srfi 152))   ; string-split 

(define (printf format-string . format-list)
  (display (apply format format-string format-list)))

;; Read the lines of the file at PATH into a list.
(define (read-lines path)
  (call-with-input-file path
    (lambda (p)
      (let loop ()
        (let ((line (read-line p)))
          (if (eof-object? line)
              '()
              (cons line (loop))))))))

(define-record-type instr
  (make-instr type id x y id-1 id-2)
  instr?
  (type instr-type)
  (id instr-id)
  (x instr-x)
  (y instr-y)
  (id-1 instr-id-1)
  (id-2 instr-id-2)
  (value-x instr-value-x set-instr-value-x!)
  (value-y instr-value-y set-instr-value-y!))

(set-record-type-writer!
  (make-instr 'at "A" 0 0 "B" "C")
  (lambda (value port mode recur)
    (display "#<instr " port)
    (recur (instr-type value))
    (display " " port)
    (recur (instr-id value))
    (display " " port)
    (recur (instr-x value))
    (display " " port)
    (recur (instr-y value))
    (display " " port)
    (recur (instr-id-1 value))
    (display " " port)
    (recur (instr-id-2 value))
    (display " " port)
    (recur (instr-value-x value))
    (display " " port)
    (recur (instr-value-y value))
    (display ">" port)))

(define (part->x-y part)
  (let* ((x-y (string-split part ","))
         (x (string->number (first x-y)))
         (y (string->number (second x-y))))
    (values x y)))

(define (make-at-instr parts)
  (let-values (((x y) (part->x-y (fourth parts))))
    (make-instr 'at
                (first parts)
                x
                y
                #f
                #f)))

(define (make-is-instr parts)
  (let-values (((x y) (part->x-y (third parts))))
    (make-instr 'is
                (first parts)
                x
                y
                (fifth parts)
                #f)))

(define (make-between-instr parts)
  (make-instr 'between
              (first parts)
              #f
              #f
              (fourth parts)
              (sixth parts)))

(define (line->instr line)
  (let* ((parts (string-split line " "))
         (num-parts (length parts)))
    (case num-parts
      ((4) (make-at-instr parts))
      ((5) (make-is-instr parts))
      ((6) (make-between-instr parts)))))

(define *test-lines*
  '("A is at 10606,13707"
    "B is +17,-161 from A"
    "C is -91,+60 from D"
    "E is at 10379,13888"
    "G is +0,-0 from H"
    "SHOVEL is between F and C"
    "F is at 9960,13817"
    "D is between E and B"))

(define *lines* (read-lines "day-07-data.txt"))
(define *test-instrs* (map line->instr *test-lines*))
(define *instrs* (map line->instr *lines*))

(define (make-instr-map instrs)
  (let ((ht (make-hash-table)))
    (let loop ((instrs instrs))
      (if (null? instrs)
          ht
          (let ((instr (car instrs)))
            (hash-table-set! ht (instr-id instr) instr)
            (loop (cdr instrs)))))))

(begin
  ;; Defining in a begin because of the recursive definition
  ;; issue with using `load` in the REPL.
(define (evaluate-is instr instr-map)
  (let ((from (hash-table-ref instr-map (instr-id-1 instr))))
    (let-values (((from-x from-y) (evaluate-instr from instr-map)))
      (values (+ from-x (instr-x instr))
              (+ from-y (instr-y instr))))))
      
(define (evaluate-between instr instr-map)
  (let ((from (hash-table-ref instr-map (instr-id-1 instr)))
        (to (hash-table-ref instr-map (instr-id-2 instr))))
    (let-values (((from-x from-y) (evaluate-instr from instr-map))
                 ((to-x to-y) (evaluate-instr to instr-map)))
      (values (/ (+ from-x to-x) 2)
              (/ (+ from-y to-y) 2)))))

(define (evaluate-instr instr instr-map)
  (case (instr-type instr)
    ((at) (values (instr-x instr) (instr-y instr)))
    ((is) (evaluate-is instr instr-map))
    ((between) (evaluate-between instr instr-map))))
)

(define (execute-instructions instrs first-id)
  (let* ((instr-map (make-instr-map instrs))
         (first-instr (hash-table-ref instr-map first-id)))
    (evaluate-instr first-instr instr-map)))

(let-values (((x y) (execute-instructions *test-instrs* "SHOVEL")))
  (printf "Should be (10185, 13797): (~a, ~a)~%" x y))

(let-values (((x y) (execute-instructions *instrs* "SHOVEL")))
  (printf "Part 1: (~a, ~a)~%" x y))

;; Part 2: some locations can only be found by solving several
;; instructions together, so treat every instruction as a linear
;; equation and solve the system by substitution (Gaussian elimination).
;;
;; A linear expression is a list (cx cy (name . coef) ...) meaning
;; (cx, cy) + sum of coef * name.  The same coefficients apply to x and
;; y, so one expression carries both constants.
(define (lin-const x y) (list x y))
(define (lin-var name) (list 0 0 (cons name 1)))

;; Add C to NAME's coefficient in the alist TERMS, dropping zeros.
(define (add-term terms name c)
  (cond ((null? terms) (if (zero? c) '() (list (cons name c))))
        ((equal? (caar terms) name)
         (let ((s (+ (cdar terms) c)))
           (if (zero? s) (cdr terms) (cons (cons name s) (cdr terms)))))
        (else (cons (car terms) (add-term (cdr terms) name c)))))

;; E1 + K * E2
(define (lin-add e1 e2 k)
  (cons* (+ (car e1) (* k (car e2)))
         (+ (cadr e1) (* k (cadr e2)))
         (fold (lambda (t acc) (add-term acc (car t) (* k (cdr t))))
               (cddr e1) (cddr e2))))

;; The instruction as an expression that must equal zero.
(define (instr->lin instr)
  (let ((z (lin-var (instr-id instr))))
    (case (instr-type instr)
      ((at) (lin-add z (lin-const (instr-x instr) (instr-y instr)) -1))
      ((is) (lin-add (lin-add z (lin-var (instr-id-1 instr)) -1)
                     (lin-const (instr-x instr) (instr-y instr)) -1))
      ((between) (lin-add (lin-add (lin-add z z 1)
                                   (lin-var (instr-id-1 instr)) -1)
                          (lin-var (instr-id-2 instr)) -1)))))

;; Replace every name in E that has a solution in SUBST.
(define (substitute e subst)
  (let ((t (find (lambda (t) (hash-table-contains? subst (car t))) (cddr e))))
    (if t
        (substitute (lin-add (lin-add e (lin-var (car t)) (- (cdr t)))
                             (hash-table-ref subst (car t))
                             (cdr t))
                    subst)
        e)))

(define (solve-instructions instrs target)
  (let ((subst (make-hash-table)))  ; name -> expression it equals
    (for-each
     (lambda (instr)
       (let ((e (substitute (instr->lin instr) subst)))
         ;; If no names remain, the equation is redundant.  Otherwise
         ;; solve e = 0 for its first name: v = -(e - c*v) / c.
         (if (pair? (cddr e))
             (let ((v (caaddr e)) (c (cdaddr e)))
               (hash-table-set! subst v
                                (lin-add (lin-const 0 0)
                                         (lin-add e (lin-var v) (- c))
                                         (/ -1 c)))))))
     instrs)
    (let ((e (substitute (lin-var target) subst)))
      (if (pair? (cddr e))
          (error "not determined:" target)
          (values (exact (round (car e))) (exact (round (cadr e))))))))

(let-values (((x y) (solve-instructions *test-instrs* "SHOVEL")))
  (printf "Solver check, should be (10185, 13797): (~a, ~a)~%" x y))

(let-values (((x y) (solve-instructions *instrs* "SHOVEL")))
  (printf "Solver check, should match Part 1: (~a, ~a)~%" x y))

(let-values (((x y) (solve-instructions *instrs* "X")))
  (printf "Part 2: (~a, ~a)~%" x y))
