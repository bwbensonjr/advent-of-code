(import (emit base)
        (srfi 1)      ; first, ...
        (scheme file) ; call-with-input-file
        (srfi 28)     ; format
        (srfi 152))   ; string-split 

(define *largest-input* 1000000000)

;; Read the contents of the file at `path` into a string.
(define (file->string path)
  (call-with-input-file path
    (lambda (p) (read-string *largest-input* p))))

(define (printf format-string . format-list)
  (display (apply format format-string format-list)))

(define (get-param param-str)
  (let ((parts (string-split param-str ": ")))
    (second parts)))

(define (get-params params-str)
  (let* ((params (string-split params-str "\n"))
         (seed (get-param (first params)))
         (pwd-start (string->number (get-param (second params))))
         (pwd-len (string->number (get-param (third params)))))
    (list seed pwd-start pwd-len)))

(define *test-param-str*
  "Seed: abcde\nPassword start: 60\nPassword length: 8")
(define *test-params* (get-params *test-param-str*))
(define *param-str* (file->string "day-08-data.txt"))
(define *params* (get-params *param-str*))

(printf "Test parameters: ~a~%" *test-params*)
(printf "Parameters: ~a~%" *params*)

(define (string-reverse str)
  (list->string (reverse (string->list str))))

(define (extend-string str n)
  (let ((ext (substring str n (+ n n 1))))
    (string-append str (string-reverse ext))))

(define (generate-password seed pwd-start pwd-len)
  (let ((min-size (+ pwd-start pwd-len)))
    (let step ((str seed) (n 0))
      (let ((ext-str (extend-string str n)))
        (if (>= (string-length ext-str) min-size)
            (substring ext-str (- pwd-start 1) (- min-size 1))
            (step ext-str (+ n 1)))))))

(printf "Should be 'dceacbed': ~a~%" (apply generate-password *test-params*))
(printf "Part 1: ~a~%" (apply generate-password *params*))

(define *prefix* "100000000000000")

(define (extend-start prefix-str pwd-start)
  (string->number (string-append prefix-str
                                 (number->string pwd-start))))

(define (generate-password-prefix seed pwd-start pwd-len)
  (generate-password (string-append *prefix* seed)
                     (extend-start *prefix* pwd-start)
                     pwd-len))

(printf "Should be 'edebcaac': ~a~%"
        (apply generate-password-prefix *test-params*))
(printf "Part 2': ~a~%"
        (apply generate-password-prefix *params*))
