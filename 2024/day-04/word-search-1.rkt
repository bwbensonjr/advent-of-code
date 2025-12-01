#lang racket

;; https://adventofcode.com/2024/day/4

(define (main)
  (let* ((args (current-command-line-arguments))
         (input-file-name (vector-ref args 0))
         (search-word (vector-ref args 1))
         (word-count (word-search-1 input-file-name
                                    search-word)))
    (printf "~a\n" word-count)))

(define (word-search-1 file-name search-word)
  (num-occurrences search-word
                   (read-lines-as-char file-name)))

;; Read a file as a list of strings.
;;
(define (read-lines-as-char file-name)
  (with-input-from-file file-name
    (lambda ()
      (for/list ([line (in-lines)])
        (string->list line)))))

;; Transpose the rows and columns of a list of lists.
;;
(define (transpose lst)
  (if (or (null? lst)
          (null? (car lst)))
      '()
      (cons (map car lst)
            (transpose (map cdr lst)))))

(define (matrix-ref lst x y)
  (list-ref (list-ref lst y) x))

(define (diagonals lst pos-slope)
  (let ((n (length lst))
        (m (length (first lst))))
    (for/list ([d (range (- (+ n m) 1))])
      (for/list ([y (range (max 0 (+ (- d m) 1))
                           (min n (+ d 1)))])
        (let ((x (if pos-slope
                     (- d y)
                     (+ y (- m d 1)))))
          (matrix-ref lst x y))))))

(define (filter-by-length lst min-length)
  (filter (lambda (sublist)
            (>= (length sublist) min-length))
          lst))

(define (strings-to-search matrix)
  (let* ((rows matrix)
         (columns (transpose matrix))
         (pos-diags (diagonals matrix #t))
         (neg-diags (diagonals matrix #f))
         (forward-words (append rows
                                columns
                                pos-diags
                                neg-diags))
         (reverse-words (map reverse forward-words))
         (word-list (map list->string
                         (append forward-words
                                 reverse-words))))
    word-list))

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
  (let ((matches (all-matches re str)))
    (if matches
        (length matches)
        0)))
        
(define (num-occurrences word matrix)
  (apply + (map (lambda (str)
                  (match-count word str))
                (strings-to-search matrix))))

(main)

