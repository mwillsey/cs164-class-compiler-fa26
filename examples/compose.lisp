(define (compose f g) (lambda (x) (f (g x))))
(define (inc x) (add1 x))
(define (double x) (+ x x))

(do
  (print ((compose inc double) 5))
  (newline)
  (print ((compose double inc) 5)))
