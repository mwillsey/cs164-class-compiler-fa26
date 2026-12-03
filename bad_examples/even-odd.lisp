; missed: the recursion bottoms out at the depth limit
(define (even? n) (if (zero? n) true (odd? (sub1 n))))
(define (odd? n) (if (zero? n) false (even? (sub1 n))))

(print (add1 (even? (read-num))))
