(define (adder n) (lambda (x) (+ x n)))
(define add5 (adder 5))
(add5 10)
((adder 1) 1)
