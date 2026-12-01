(define (iter f n acc)
  (if (zero? n) acc (iter f (sub1 n) (f acc))))

(let ((k 3))
  (print (iter (lambda (a) (+ a k)) 300 0)))
