#lang racket

;; https://adventofcode.com/2024/day/4

;; Read a file as a list of strings.
;;
(define (read-lines file-name)
  (with-input-from-file file-name
    (lambda ()
      (for/list ([line (in-lines)])
        line))))

(define (dot-string size)
  (list->string
   (for/list ([n size])
     #\.)))

(define (search-reg-exps line-width)
  (let ((skip (dot-string (- line-width 2))))
    (list
     (string-append "M.M" skip "A" skip "S.S")
     (string-append "M.S" skip "A" skip "M.S")
     (string-append "S.M" skip "A" skip "S.M")
     (string-append "S.S" skip "A" skip "M.M")
     )))

(define (all-matches regex str)
  (let loop ([start 0]
             [results '()])
    (define match (regexp-match-positions regex str start))
    (if match
        (let ([match-start (caar match)]
              [match-end (cdar match)])
          (loop (add1 match-start)
                (cons (substring str match-start match-end) results)))
        (reverse results))))

(define (match-count re str)
  (length (all-matches re str)))

(define (x-mas-count re-list str)
  (apply + (map (lambda (re)
                  (match-count re str))
                re-list)))

(define (three-line-strings word-lines)
  (if (< (length word-lines) 3)
      '()
      (cons (apply string-append
                   (take word-lines 3))
            (three-line-strings (rest word-lines)))))

(define (total-count reg-exps word-lines)
  (apply +
         (map (lambda (str)
                (x-mas-count reg-exps str))
              (three-line-strings word-lines))))

;; Input file name is passed as first argument
(define input-file-name
  (vector-ref (current-command-line-arguments) 0))
; (define input-file-name "data-practice.txt")

(define word-search-lines
  (read-lines input-file-name))
(define line-width
  (string-length (first word-search-lines)))
(define search-res (search-reg-exps line-width))

(define x-count (total-count search-res word-search-lines))
(printf "~a\n" x-count)

