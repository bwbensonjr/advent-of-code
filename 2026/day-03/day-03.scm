(import (scheme base)
        (scheme file)
        (srfi 28)     ; format
        (srfi 152))   ; string-index

(define *largest-input* 1000000000)

;; Read the contents of the file at `path` into a string.
(define (file->string path)
  (call-with-input-file path
    (lambda (p) (read-string *largest-input* p))))

(define *test-maps*
  '("#...#\n.....\n.....\n.....\n#...#\n"
    ".#..#\n.....\n.....\n.#..#\n.....\n"
    ".....\n.....\n.##..\n.##..\n.....\n"
    "#.###\n.##.#\n##.##\n.#.#.\n.##.#\n"
    "#..#\n.##.\n.##.\n#..#\n"
    "#...#\n.....\n..#.#\n.....\n#.#.#\n"
    "#...#..\n.......\n..#...#\n.......\n#...#..\n.......\n..#...#\n"
    ".##..\n.##.#\n.....\n#.##.\n..##.\n"
    "#.#.#\n.....\n#.#.#\n.....\n#.#.#\n"
    "#####\n#####\n#####\n#####\n#####\n"))

(define *test-map-counts*
  '(1 1 1 1 2 2 2 2 5 30))

(define *map* (file->string "data-map.txt"))

(define (map-width m)
  (string-index m (lambda (ch) (char=? ch #\newline))))

;; Assume square maps for now
(define (map-height m)
  (map-width m))

(define (map-ref m w x y)
  (string-ref m (+ (* y (+ w 1)) x)))

(define (map-tree? m w x y i)
  (and (char=? (map-ref m w x y) #\#)
       (char=? (map-ref m w (+ x i) y) #\#)
       (char=? (map-ref m w x (+ y i)) #\#)
       (char=? (map-ref m w (+ x i) (+ y i)) #\#)))

(define (num-squares m width x y)
  (let ((n (min (- width x) (- width y))))
    (let loop ((i 1) (nsq 0))
      (if (= i n)
          nsq
          (if (map-tree? m width x y i)
              (loop (+ i 1) (+ nsq 1))
              (loop (+ i 1) nsq))))))

(define (total-squares m)
  (let* ((width (map-width m))
         (max-count (- width 1)))
    (let loop ((x 0) (y 0) (nsq 0))
      (cond
       ((= y max-count) nsq)
       ((= x max-count) (loop 0 (+ y 1) nsq))
       (else (loop (+ x 1)
                   y
                   (+ nsq (num-squares m width x y))))))))

(define (log-square-counts caption m)
  (display (format "~a: ~a~%" caption (total-squares m))))

(for-each
 (lambda (m m-count)
   (log-square-counts (format "Should be ~a" m-count) m))
 *test-maps*
 *test-map-counts*)
(log-square-counts "Part 1" *map*)

(define *test-maps-2*
  '("#...#\n.....\n.....\n.....\n#...#\n"
    ".#...\n....#\n.....\n#....\n...#.\n"
    "..#..\n.....\n#...#\n.....\n..#..\n"
    "....#..\n.......\n#......\n.......\n......#\n.......\n..#....\n"
    "#..#..#\n.......\n.......\n#..#..#\n.......\n.......\n#..#..#\n"
    "..#....\n....#..\n.#....#\n...#...\n#....#.\n..#....\n....#..\n"
    "#.###\n.##.#\n##.##\n.#.#.\n.##.#\n"
    "#######\n#######\n#######\n#######\n#######\n#######\n#######\n"))

(define *test-map-counts-2*
  '(1 1 1 1 6 6 5 196))

(define (map-tree-2? m w x y x2 y2)
  (if (char=? (map-ref m w x y) #\#)
      (if (char=? (map-ref m w x2 y2) #\#)
          (let* ((dx (- x2 x))
                 (dy (- y2 y))
                 (x3 (- x2 dy))
                 (y3 (+ y2 dx)))
            (if (and (>= x3 0)
                     (< x3 w)
                     (>= y3 0)
                     (< y3 w)
                     (char=? (map-ref m w x3 y3) #\#))
                (let ((x4 (- x3 dx))
                      (y4 (- y3 dy)))
                  (and (>= x4 0)
                       (< x4 w)
                       (>= y4 0)
                       (< y4 w)
                       (char=? (map-ref m w x4 y4) #\#)))
                #f))
          #f)
      #f))

(define (num-squares-2 m width x y)
  (let loop ((x2 (+ x 1)) (y2 y) (nsq 0))
    (cond
     ((= y2 width) nsq)
     ((= x2 width) (loop (+ x 1) (+ y2 1) nsq))
     (else (loop (+ x2 1)
                 y2
                 (if (map-tree-2? m width x y x2 y2)
                     (+ nsq 1)
                     nsq))))))

(define (total-squares-2 m)
  (let* ((width (map-width m))
         (max-count (- width 1)))
    (let loop ((x 0) (y 0) (nsq 0))
      (cond
       ((= y max-count) nsq)
       ((= x max-count) (loop 0 (+ y 1) nsq))
       (else (loop (+ x 1)
                   y
                   (+ nsq (num-squares-2 m width x y))))))))

(define (log-square-counts-2 caption m)
  (display (format "~a: ~a~%" caption (total-squares-2 m))))

(for-each
 (lambda (m m-count)
   (log-square-counts-2 (format "Should be ~a" m-count) m))
 *test-maps-2*
 *test-map-counts-2*)
(log-square-counts-2 "Part 2" *map*)
