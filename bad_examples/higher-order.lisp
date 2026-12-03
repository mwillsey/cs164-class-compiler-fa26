(define (twice f x) (f (f x)))
(define (small? n) (< n 10))

(let ((n (read-num)))
  (print (if (< n 10) n (twice small? n))))
