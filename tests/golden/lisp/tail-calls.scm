(define (loop n) (if (eq? n 0) 'done (loop (- n 1))))
(loop 1000000)
