(let loop ((i 0) (acc '())) (if (eq? i 5) acc (loop (+ i 1) (cons i acc))))
