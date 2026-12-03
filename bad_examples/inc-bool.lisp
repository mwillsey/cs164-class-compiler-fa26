(define (inc x) (add1 x))

(let ((n (read-num)))
  (print (if (zero? n) (inc n) (inc (zero? n)))))
