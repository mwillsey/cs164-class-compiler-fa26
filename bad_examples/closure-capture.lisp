(define (adder n) (lambda (x) (+ x n)))

(let ((n (read-num)))
  (print (if (zero? n) 0 ((adder true) n))))
