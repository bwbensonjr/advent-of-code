(import (emit base)
        (emit write)  ; set-record-type-writer!
        (scheme file) ; call-with-input-file
        (srfi 1)      ; append-map, take
        (srfi 28)     ; format
        (srfi 132)    ; list-sort 
        (srfi 152))   ; string-split 

(define (printf format-string . format-list)
  (display (apply format format-string format-list)))

(define *test-lines*
  '("7-8"
    "6-9,8"
    "1-4,6"
    "5-7,6,2"
    "9-2,4"
    "3-1"
    "8-3"))

(define (line->pairs line)
  (let* ((p (string-split line "-"))
         (n (string->number (car p)))
         (ms (map string->number (string-split (cadr p) ","))))
    (map (lambda (m) (cons n m)) ms)))

(define *test-pairs* (append-map line->pairs *test-lines*))

(define-record-type graph
  (raw-make-graph nodes)
  graph?
  (nodes graph-nodes set-graph-nodes!))

(define (graph-node-list g)
  (hash-table-values (graph-nodes g)))

(define (graph-size g)
  (length (hash-table-keys (graph-nodes g))))

(define (graph-corner-center-dist g)
  (let-values (((n m) (exact-integer-sqrt (graph-size g))))
    (- n 1)))

(define (graph-side-length g)
  (let-values (((n m) (exact-integer-sqrt (graph-size g))))
    n))

(define (make-empty-graph)
  (raw-make-graph (make-hash-table)))

(define-record-type node
  (make-node name neighbors)
  node?
  (name node-name)
  (neighbors node-neighbors set-node-neighbors!))

(set-record-type-writer! (make-node 0 '())
  (lambda (value port mode recur)
    (display "#<node " port)
    (recur (node-name value))
    (display " " port)
    (recur (node-neighbors value))
    (display ">" port)))

(define (node-num-neighbors node)
  (length (node-neighbors node)))

(define (graph-ensure-node g n)
  (let ((nodes (graph-nodes g)))
  (if (hash-table-contains? nodes n)
      (hash-table-ref nodes n)
      (let ((node (make-node n '())))
        (hash-table-set! nodes n node)
        node))))

(define (graph-node g n)
  (hash-table-ref (graph-nodes g) n))

(define (add-neighbor! node m)
  (set-node-neighbors! node (cons m (node-neighbors node))))

(define (graph-add-neighbors g n m)
  (let ((node-n (graph-ensure-node g n))
        (node-m (graph-ensure-node g m)))
    (add-neighbor! node-n m)
    (add-neighbor! node-m n)))

(define (graph-corners g)
  (take (list-sort (lambda (n m)
                     (< (node-num-neighbors n)
                        (node-num-neighbors m)))
                   (graph-node-list g))
        4))

;; Represent the graph as a hash table mapping the node number
;; to a list of connected nodes (as numbers).
(define (make-graph pairs)
  (let ((g (make-empty-graph)))
    (let loop ((pairs pairs))
      (if (null? pairs)
          g
          (let* ((p (car pairs))
                 (n (car p))
                 (m (cdr p)))
            (graph-add-neighbors g n m)
            (loop (cdr pairs)))))))

;; Breadth-first search over G starting from each node in STARTS.
;; Calls (VISIT node distance) exactly once for every reachable node,
;; in order of increasing distance. Works level by level: FRONTIER
;; holds the nodes at distance D, and NEXT collects distance D+1.
(define (graph-bfs* g starts visit)
  (let ((seen (make-hash-table)))
    (for-each (lambda (node) (hash-table-set! seen (node-name node) #t))
              starts)
    (let loop ((frontier starts) (d 0))
      (if (not (null? frontier))
          (let ((next '()))
            (for-each
             (lambda (node)
               (visit node d)
               (for-each
                (lambda (m)
                  (if (not (hash-table-contains? seen m))
                      (begin
                        (hash-table-set! seen m #t)
                        (set! next (cons (graph-node g m) next)))))
                (node-neighbors node)))
             frontier)
            (loop next (+ d 1)))))))

(define (graph-bfs g start visit)
  (graph-bfs* g (list start) visit))

(define (graph-distances g start)
  (let ((dist (make-hash-table)))
    (graph-bfs g start
               (lambda (node d) (hash-table-set! dist (node-name node) d)))
    dist))

(define *test-graph* (make-graph *test-pairs*))

(define (center-node g)
  (let* ((center-dist (graph-corner-center-dist g))
         (corners (graph-corners g))
         (dists (map (lambda (n) (hash-table->alist (graph-distances g n))) corners)))
    (caar (apply lset-intersection equal? dists))))

(printf "Should be 6: ~a~%" (center-node (make-graph *test-pairs*)))

;; Read the lines of the file at PATH into a list.
(define (read-lines path)
  (call-with-input-file path
    (lambda (p)
      (let loop ((acc '()))
        (let ((line (read-line p)))
          (if (eof-object? line)
              (reverse acc)
              (loop (cons line acc))))))))

(printf "Part 1: ~a~%"
        (center-node
         (make-graph
          (append-map line->pairs
                      (read-lines "day-06-data.txt")))))

(define (shortest-distance-node nodes dists)
  (caar (list-sort (lambda (a b) (< (cdr a) (cdr b)))
                   (map (lambda (n)
                          (cons n (hash-table-ref dists (node-name n))))
                        nodes))))

(define (compute-coordinates node side-length a-dists b-dists)
  (let* ((name (node-name node))
         (d-a (hash-table-ref a-dists name))
         (d-b (hash-table-ref b-dists name))
         (x (/ (+ (- d-a d-b) (- side-length 1)) 2))
         (y (- d-a x)))
    (cons x y)))

(define (assign-coordinates g)
  (let* ((corners (graph-corners g))
         (a (car corners))
         (others (cdr corners))
         (a-dists (graph-distances g a))
         (b (shortest-distance-node others a-dists))
         (b-dists (graph-distances g b))
         (coords (make-hash-table))
         (side-length (graph-side-length g)))
    (for-each
     (lambda (n)
       (hash-table-set! coords
                        (node-name n)
                        (compute-coordinates n side-length a-dists b-dists)))
     (graph-node-list g))
    coords))
    
(define *graph* (make-graph (append-map line->pairs (read-lines "day-06-data.txt"))))
(define *coords* (assign-coordinates *graph*))
(printf "1: ~a, 2: ~a, 3: ~a, 2026: ~a~%"
        (hash-table-ref *coords* 1)
        (hash-table-ref *coords* 2)
        (hash-table-ref *coords* 3)
        (hash-table-ref *coords* 2026))
