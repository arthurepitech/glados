(define (fold f acc l) (if (null? l) acc (fold f (f acc (car l)) (cdr l))))
(fold + 0 '(1 2 3 4 5))
(fold (lambda (acc x) (cons x acc)) '() '(1 2 3))
