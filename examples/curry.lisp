(define (curry3 x)
  (lambda (y) (lambda (z) (+ x (- y z)))))

(print (((curry3 1) 10) 3))
