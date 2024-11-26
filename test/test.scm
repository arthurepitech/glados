; Utilise toutes les opérations requises :
(define numbers '(1 2 3 4 5))  
(define empty-list '())        
(car numbers)                  ; => 1
(cdr numbers)                  ; => (2 3 4 5)
(null? empty-list)            ; => #t
(cons 0 numbers)              ; => (0 1 2 3 4 5)
(append numbers '(6 7 8))     ; => (1 2 3 4 5 6 7 8)
(length numbers)              ; => 5