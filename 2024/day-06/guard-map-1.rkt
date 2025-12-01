#lang racket

(require math/array)

(define (main)
  ; (define file-name "data-practice.txt")
  (define file-name (vector-ref (current-command-line-arguments) 0))
  (define map-string (file->string file-name))
  (define map-lines (string-split map-string "\n"))
  (define m-width (string-length (first map-lines)))
  (define m-height (length map-lines))
  (define g-map (guard-map map-string m-width m-height)))

(struct guard-map
  (str width height)
  #:transparent)

(define (coords-to-ref x y w)
  (+ (* (+ w 1) y) x))

(define (ref-to-coords i w)
  (let* ((y (quotient i (+ w 1)))
         (x (remainder i (+ w 1))))
    (list x y)))

(define (g-map-ref gm x y)
  (string-ref (guard-map-str gm)
              (coords-to-ref x y (guard-map-width gm))))

(define (g-map-pos gm)
  #f)


(define (file->string file-name)
  (with-input-from-file file-name
    (lambda ()
      (port->string))))
