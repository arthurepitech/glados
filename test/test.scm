; Tests de valeurs simples
42                      ; Devrait afficher 42
"hello"                 ; Devrait afficher "hello"
#t                      ; Devrait afficher #t
#f                      ; Devrait afficher #f

; Test de define et symboles
(define x 42)           ; Définit x à 42
x                      ; Devrait afficher 42
(+ x 10)               ; Devrait afficher 52
(- 15 5)               ; Devrait afficher 10
(* 4 5)                ; Devrait afficher 20
(div 10 2)             ; Devrait afficher 5
(div 10 3)             ; Devrait afficher 3
(mod 10 3)             ; Devrait afficher 1

; Test de quote et listes vides
'()                    ; Devrait afficher ()
(quote ())             ; Devrait afficher ()
'(1 2 3)              ; Devrait afficher (1 2 3)
(quote (1 2 3))        ; Devrait afficher (1 2 3)
'(a b c)              ; Devrait afficher (a b c)

; Test de lambda
(define add (lambda (x y) (+ x y)))  ; Définit la fonction add
(add 3 4)              ; Devrait afficher 7
(define sub (lambda (x y) (- x y)))  ; Définit la fonction sub
(sub 10 3)             ; Devrait afficher 7

; Test de if
(if #t 1 2)            ; Devrait afficher 1
(if #f 1 2)            ; Devrait afficher 2
(if (< 1 2) 3 4)       ; Devrait afficher 3
(if (> 1 2) 3 4)       ; Devrait afficher 4

; Test de listes
(list 1 2 3)           ; Devrait afficher (1 2 3)
(car (list 1 2 3))     ; Devrait afficher 1
(cdr (list 1 2 3))     ; Devrait afficher (2 3)
(car '(a b c))         ; Devrait afficher a
(cdr '(a b c))         ; Devrait afficher (b c)

; Test de prédicats
(null? (list))         ; Devrait afficher #t
(null? '(1))           ; Devrait afficher #f
(list? (list 1 2))     ; Devrait afficher #t
(list? 42)             ; Devrait afficher #f
(symbol? 'abc)         ; Devrait afficher #t
(symbol? 42)           ; Devrait afficher #f

; Test de comparaisons
(= 1 1)                ; Devrait afficher #t
(= 1 2)                ; Devrait afficher #f
(!= 1 2)               ; Devrait afficher #t
(!= 1 1)               ; Devrait afficher #f
(< 1 2)                ; Devrait afficher #t
(< 2 1)                ; Devrait afficher #f
(> 2 1)                ; Devrait afficher #t
(> 1 2)                ; Devrait afficher #f
(<= 1 1)               ; Devrait afficher #t
(<= 2 1)               ; Devrait afficher #f
(>= 1 1)               ; Devrait afficher #t
(>= 1 2)               ; Devrait afficher #f

; Test de chaînes
(string-append "hello" " " "world")  ; Devrait afficher "hello world"
(string-append "a" "b" "c" "d")      ; Devrait afficher "abcd"
(string-append "")                   ; Devrait afficher ""
(string-append "x")                  ; Devrait afficher "x"
(string-append)                      ; Devrait afficher ""

; Test d'erreurs de type
(string-append "hello" 42)           ; Devrait afficher une erreur de type
(string-append 42 "world")           ; Devrait afficher une erreur de type

; Test de logique booléenne
(and #t #t)            ; Devrait afficher #t
(and #t #f)            ; Devrait afficher #f
(or #f #f)             ; Devrait afficher #f
(or #t #f)             ; Devrait afficher #t
(not #t)               ; Devrait afficher #f
(not #f)               ; Devrait afficher #t

; Test de récursion
(define factorial (lambda (n)         ; Définit la fonction factorial récursive
              (if (= n 0)
                  1
                  (* n (factorial (- n 1))))))
(factorial 5)           ; Devrait afficher 120
(factorial 0)           ; Devrait afficher 1
(fact 5)               ; Devrait afficher 120 (primitive fact)
(fact 0)               ; Devrait afficher 1 (primitive fact)

; Test de make-list
(make-list 3 'x)       ; Devrait afficher (x x x)
(make-list 10 5)        ; Devrait afficher (5 5 5 5 5 5 5 5 5 5)

; Test d'erreurs
(div 1 0)              ; Devrait afficher "Error: division by zero"
(+ 1 #t)               ; Devrait afficher "Type error: expected Integer but got Boolean"
(factorial -1)         ; Devrait afficher "Error: Invalid arguments"
