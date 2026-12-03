(define (small? n) (< n 10))

(let ((n (read-num)))
  (print (if (small? n) n 
    (add1 (small? n)))))
