(define (count n) (if (eq? n 0) 0 (+ 1 (count (- n 1)))))
(count 100000)
