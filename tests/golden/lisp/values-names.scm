(define g (if #t (lambda (x) x) 1))
g
(define k (let ((n 1)) (lambda () n)))
k
(let ((p (lambda () 1))) p)
(let loop ((i 0)) loop)
