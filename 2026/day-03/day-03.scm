(import (scheme base)
        (scheme file))

(define *largest-input* 1000000000)

;; Read the contents of the file at `path` into a string.
(define (file->string path)
  (call-with-input-file path
    (lambda (p) (read-string *largest-input* p))))

;; Find the first occurrence of a character in a string.
(define (string-index str ch)
  (let ((str-len (string-length str)))
    (let loop ((i 0))
      (cond
       ((= i str-len) #f)
       ((char=? (string-ref str i) ch) i)
       (else (loop (+ i 1)))))))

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

(define *test-map-square-counts*
  '(1 1 1 1 2 2 2 2 5 30))

(define *map* (file->string "data-map.txt"))

(define (map-width m)
  (string-index m #\newline))

;; Assume square maps for now
(define (map-height m)
  (map-width m))

(define (map-ref m x y)
  (let ((w (map-width m)))
    (string-ref m (+ (* y (+ w 1)) x))))

(define (map-tree? m x y)
  #f)

  

        
