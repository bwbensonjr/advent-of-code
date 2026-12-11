(import (emit base)
        (emit write)  ; set-record-type-writer!
        (scheme file) ; call-with-input-file
        (srfi 1)      ; first, second, ...
        (srfi 152))   ; string-split 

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
  (id-2 instr-id-2))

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
