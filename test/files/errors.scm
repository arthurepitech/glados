; Test d'erreurs
(div 1 0)              ; Devrait afficher "Error: division by zero"
(car 1)                ; Devrait afficher "Invalid type: expected list, found 1"
(cdr 1)                ; Devrait afficher "Invalid type: expected list, found 1"
(car ())                ; Devrait afficher "Unrecognized special form: ()"
(cdr ())                ; Devrait afficher "Unrecognized special form: ()"
(car (1 2 3))           ; Devrait afficher "Not a function: 1"
(and 1 2)                ; Devrait afficher "Invalid type: expected boolean, found 1"
(or 1 2)                ; Devrait afficher "Invalid type: expected boolean, found 1"
(not 1)                ; Devrait afficher "Invalid type: expected boolean, found 1"

; Test d'erreurs de type
(string-append "hello" 42)           ; Devrait afficher "Invalid type: expected string, found 42"
(string-append 42 "world")           ; Devrait afficher "Invalid type: expected string, found 42"
