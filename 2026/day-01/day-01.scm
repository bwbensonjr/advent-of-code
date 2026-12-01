(import (scheme base)
        (scheme write)
        (scheme file))

(define (read-lines path)
  (call-with-input-file path
    (lambda (p)
      (let loop ((acc '()))
        (let ((line (read-line p)))
          (if (eof-object? line)
              (reverse acc)
              (loop (cons line acc))))))))

(write (read-lines "data-example.txt"))
(newline)


