; Définit une variable x avec la valeur 42
(define x 42)  ; => 42

; Ajoute 10 à la valeur de x (42 + 10)
(+ x 10)  ; => 52

; Vérifie si x est inférieur à 50 (42 < 50)
(if (< x 50) #t #f)  ; => #t

; Définit une fonction 'add' qui prend deux paramètres et les additionne
(define add (lambda (a b) (+ a b)))  ; => <function>

; Appelle la fonction 'add' avec les arguments 3 et 4
(add 3 4)  ; => 7

; Définit une fonction 'multiply' qui prend deux paramètres et les multiplie
(define (multiply a b) (* a b))  ; => <function>

; Appelle la fonction 'multiply' avec les arguments 6 et 7
(multiply 6 7)  ; => 42

; Définit une fonction 'fact' qui calcule la factorielle d'un nombre
(define (fact n)
  (if (eq? n 1)
      1
      (* n (fact (- n 1)))))  ; => <function>

; Appelle la fonction 'fact' avec l'argument 5
(fact 5)  ; => 120

; Définit une liste de nombres
(define numbers '(1 2 3 4 5))  ; => (1 2 3 4 5)

; Définit une liste vide
(define empty-list '())  ; => ()

; Définit une liste avec des éléments mixtes
(define mixed-list '(1 "hello" #t 42))  ; => (1 "hello" #t 42)

; Utilise car pour obtenir le premier élément
(car numbers)  ; => 1

; Utilise cdr pour obtenir le reste de la liste
(cdr numbers)  ; => (2 3 4 5)

; Vérifie si une liste est vide
(null? empty-list)  ; => #t
(null? numbers)     ; => #f

; Construit une nouvelle liste avec cons
(cons 0 numbers)  ; => (0 1 2 3 4 5)

; Concatène deux listes
(append numbers '(6 7 8))  ; => (1 2 3 4 5 6 7 8)

; Obtient la longueur d'une liste
(length numbers)  ; => 5





; Testing list function
(define my-list (list 1 2 3 4))  ; => (1 2 3 4)
my-list

; Testing car
(car my-list)  ; => 1

; Testing cdr
(cdr my-list)  ; => (2 3 4)

; Testing cons
(cons 0 my-list)  ; => (0 1 2 3 4)

; Testing append
(append my-list '(5 6))  ; => (1 2 3 4 5 6)

; Testing length
(length my-list)  ; => 4

; Testing null?
(null? '())        ; => #t
(null? my-list)    ; => #f
