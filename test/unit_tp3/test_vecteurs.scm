;; Test 1 : création d'un vecteur et vérification de sa taille
(define v (make-vector 3 5))
($println (vector-length v))

;; Test 2 : lecture du premier élément
($println (vector-ref v 0))

;; Test 3 : lecture du dernier élément
($println (vector-ref v 2))

;; Test 4 : modification d'un élément
(vector-set! v 1 10)
($println (vector-ref v 1))

;; Test 5 : vérifier que les autres éléments ne changent pas
($println (vector-ref v 0))

;; Test 6 : vérifier que v est un vecteur
($println (vector? v))

;; Test 7 : vérifier qu'un entier n'est pas un vecteur
($println (vector? 42))

;; Test 8 : création d'un vecteur vide
(define vide (make-vector 0 0))
($println (vector-length vide))

;3
;5
;5
;10
;5
;#t
;#f
;0
