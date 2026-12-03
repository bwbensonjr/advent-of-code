(import (scheme base)
        (scheme file))

(define *largest-input* 1000000000)

;; Read the contents of the file at `path` into a string.
(define (file->string path)
  (call-with-input-file path
    (lambda (p) (read-string *largest-input* p))))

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
  (let ((d (modulo (- to from) n)))
    (if (= d 0)
        n
        d)))

(define (waypoint-distance from to indexes n)
  (let ((from-i (hash-table-ref indexes from))
        (to-i (hash-table-ref indexes to)))
    (steps from-i to-i n)))

(define (total-distance program pattern)
  (let* ((pattern-n (string-length pattern))
         (indexes (make-string-index pattern))
         (program-n (string-length program)))
    (let loop ((i 1)
               (acc 0))
      (if (= i program-n)
          acc
          (let ((from (string-ref pattern (- i 1)))
                (to (string-ref pattern i)))
            (display 
            (loop (+ i 1)
                  (+ acc (waypoint-distance from
                                            to
                                            indexes
                                            pattern-n))))))))

(define (log-total-distance program pattern description)
  (display description)
  (display ": ")
  (write program)
  (display " -> ")
  (display (total-distance program pattern))
  (newline))

(log-total-distance "obbvb" "roygbv" "Should be 16")
(log-total-distance "roygbv" "roygbv" "Example 11")
(log-total-distance "vbgyor" "roygbv" "Example 30")
(log-total-distance "vvvvvv" "roygbv" "Example 35")

 


