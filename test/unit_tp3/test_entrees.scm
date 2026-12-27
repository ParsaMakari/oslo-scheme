;; Test 1 : lecture d'un entier
(define n (read))
($println n)

;; Test 2 : lecture d'un deuxième entier
(define m (read))
($println ($+ n m))

;; Test 3 : lecture d'un booléen
(define b (read))
($println b)

;; Test 4 : lecture d'une liste
(define liste (read))
($println (car liste))

;; Test 5 : accéder au deuxième élément
($println (car (cdr liste)))

;12
;20
;#t
;5
;10
