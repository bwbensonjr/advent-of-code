(import (scheme base)
        (scheme file)
        (srfi 28))    ; format

(define *largest-input* 1000000000)

;; Read the contents of the file at `path` into a string.
(define (file->string path)
  (call-with-input-file path
    (lambda (p) (read-string *largest-input* p))))

;; Remove a newline as the last character of a string, if present
(define (remove-trailing-newline str)
  (let ((len (string-length str)))
    (if (char=? (string-ref str (- len 1)) #\newline)
        (substring str 0 (- len 1))
        str)))

(define (read-program path)
  (remove-trailing-newline (file->string path)))

;; Return a hashtable that maps the characters
;; in the string to the character's 0-based index
;; in the string. This assumes that each character
;; occurs only one time.
(define (make-string-index str)
  (let ((n (string-length str))
        (ht (make-hash-table)))
    (let loop ((i 0))
      (if (= i n)
          ht
          (let ((ch (string-ref str i)))
            (hash-table-set! ht ch i)
            (loop (+ i 1)))))))

;; Returns the number of steps to get from index `from`
;; to index `to` where indexes are 0..n-1.
(define (steps from to n)
  (+ 1 (modulo (- to from 1) n)))

(define (waypoint-distance from to indexes n)
  (let ((from-i (hash-table-ref indexes from))
        (to-i (hash-table-ref indexes to)))
    (steps from-i to-i n)))

(define (total-distance program pattern)
  (let* ((pattern-n (string-length pattern))
         (indexes (make-string-index pattern))
         (program-n (string-length program)))
    (let loop ((i 0)
               (from (string-ref pattern 0))
               (acc 0))
      (if (= i program-n)
          acc
          (let* ((to (string-ref program i))
                 (dist (waypoint-distance from
                                          to
                                          indexes
                                          pattern-n)))
            (loop (+ i 1) to (+ acc dist)))))))

(define (log-total-distance program pattern description)
  (display (format "~a: ~s -> ~a~%"
                   description
                   program
                   (total-distance program pattern))))

(log-total-distance "obbvb" "roygbv" "Should be 16")
(log-total-distance "roygbv" "roygbv" "Should be 11")
(log-total-distance "vbgyor" "roygbv" "Should be 30")
(log-total-distance "vvvvvv" "roygbv" "Should be 35")
(log-total-distance (read-program "data-program.txt") "roygbv" "Part 1")

;; Create a mapping from waypoint character to the count of
;; its occurrences in the program.
(define (waypoint-counts program)
  (let ((counts (make-hash-table))
        (program-len (string-length program)))
    (let loop ((i 0))
      (if (= i program-len)
          counts
          (let* ((wp (string-ref program i))
                 (cnt (hash-table-ref/default counts wp 0)))
            (hash-table-set! counts wp (+ cnt 1))
            (loop (+ i 1)))))))

(define (counts-empty? counts)
  (let loop ((keys (hash-table-keys counts)))
    (cond
     ((null? keys) #t)
     ((> (hash-table-ref counts (car keys)) 0) #f)
     (else (loop (cdr keys))))))

(define (priority-order wp pattern indexes)
  (let ((i (hash-table-ref indexes wp))
        (pattern-len (string-length pattern)))
    (let loop ((k 0)
               (wps '()))
      (if (= k pattern-len)
          (list->string (reverse wps))
          (loop (+ k 1)
                (cons (string-ref pattern
                                  (modulo (- i k)
                                          pattern-len))
                      wps))))))

(define (re-arrange-program program pattern)
  (let* ((pattern-n (string-length pattern))
         (indexes (make-string-index pattern))
         (counts (waypoint-counts program))
         (program-n (string-length program))
         (first-wp (string-ref pattern 0)))
    (let outer ((wp first-wp)
                (wps '()))
      (if (counts-empty? counts)
          (list->string (reverse wps))
          (let ((po (priority-order wp pattern indexes)))
            (let inner ((k 0))
              (let* ((to (string-ref po k))
                     (to-count (hash-table-ref/default counts to 0)))
                (if (> to-count 0)
                    (begin
                      (hash-table-set! counts to (- to-count 1))
                      (outer to (cons to wps)))
                    (inner (+ k 1))))))))))

(define (log-priority-order program pattern description)
  (display (format "~a: ~s -> ~a~%"
                   description
                   program
                   (let ((po-program (re-arrange-program program pattern)))
                     (total-distance po-program pattern)))))

(log-priority-order "rybryb" "roygbv" "Should be 32")
(log-priority-order "vrvbvg" "roygbv" "Should be 33")
(log-priority-order "groovyyoyo" "roygbv" "Should be 55")
(log-priority-order "roygbvroygbvroygbv" "roygbv" "Should be 103")
(log-priority-order (read-program "data-program.txt")
                    "roygbv"
                    "Part 2")
