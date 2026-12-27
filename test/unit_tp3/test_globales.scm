;; Test 1 : définition d'une variable globale
(define x 10)
($println x)

;; Test 2 : modification d'une variable globale
(set! x 20)
($println x)

;; Test 3 : utilisation d'une variable globale dans une procédure
(define ajouter-x
  (lambda (y)
    ($+ x y)))

($println (ajouter-x 5))

;; Test 4 : modification de la variable après création de la procédure
(set! x 30)
($println (ajouter-x 5))

;; Test 5 : définition d'une procédure globale
(define carre
  (lambda (n)
    ($* n n)))

($println (carre 6))

;10
;20
;25
;35
;36
