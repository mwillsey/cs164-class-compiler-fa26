(define (adder n) (lambda (x) (+ x n)))

(let ((add2 (adder 2)))
  (let ((add5 (adder 5)))
    (print (add2 (add5 10)))))
