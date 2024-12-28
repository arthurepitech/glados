; Tests de valeurs simples
42
"hello"
#t
#f

; Test de define et symboles
(define x 42)
x                   ; Devrait afficher 42
(+ x 10)           ; Devrait afficher 52
(- 15 5)           ; Devrait afficher 10
(* 4 5)            ; Devrait afficher 20
(div 10 2)         ; Devrait afficher 5

; Test de quote et listes vides
'()                ; Liste vide quotée
(quote ())         ; Liste vide quotée (forme longue)
'(1 2 3)          ; Liste quotée
(quote (1 2 3))    ; Liste quotée (forme longue)

; Test de lambda
(define add (lambda (x y) (+ x y)))
(add 3 4)          ; Devrait afficher 7

; Test de if
(if #t 1 2)        ; Devrait afficher 1
(if (< 1 2) 3 4)   ; Devrait afficher 3

; Test de listes
(list 1 2 3)
(car (list 1 2 3))
(cdr (list 1 2 3))

; Test de prédicats
(null? (list))
(list? (list 1 2))

; Test de comparaisons
(= 1 1)
(!= 1 2)
(< 1 2)
(> 2 1)

; Test de chaînes
(string-append "hello" " world")
(string-length "hello")

; Test de récursion
(define factorial (lambda (n) 
              (if (= n 0)
                  1
                  (* n (factorial (- n 1))))))
(factorial 5)           ; Devrait afficher 120
(fact 5)          ; Devrait afficher 120
