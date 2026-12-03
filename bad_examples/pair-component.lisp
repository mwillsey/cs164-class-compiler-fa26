(let ((p (pair (read-num) true)))
  (print (if (zero? (left p)) 0 (add1 (right p)))))
