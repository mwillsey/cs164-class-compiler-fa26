(print 
  (let ((x 2)) 
    ((lambda (y) (+ y x)) 3)
  )
)

