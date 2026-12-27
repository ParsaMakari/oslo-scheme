;; Test 1 : constante littérale représentant une liste
(define liste '(10 20 30))
($println (car liste))

;; Test 2 : accès à un élément d'une liste littérale
($println (car (cdr liste)))

;; Test 3 : constante littérale représentant un vecteur
(define vecteur '#(5 10 15))
($println (vector-length vecteur))

;; Test 4 : accès à un élément du vecteur littéral
($println (vector-ref vecteur 2))

;; Test 5 : constante structurée imbriquée
(define structure '#(5 ("allo" #\x)))
($println (vector-ref structure 0))

;; Test 6 : accès à une chaîne dans une structure imbriquée
(define interieur (vector-ref structure 1))
($println (string-length (car interieur)))

;; Test 7 : accès à un caractère dans une structure imbriquée
($println (char->integer (car (cdr interieur))))

;; Test 8 : let nommé utilisé comme boucle
($println
  (let boucle ((n 5)
               (acc 0))
    (if ($= n 0)
        acc
        (boucle ($- n 1) ($+ acc n)))))

;; Test 9 : let nommé avec une autre valeur initiale
($println
  (let somme ((n 3)
              (acc 10))
    (if ($= n 0)
        acc
        (somme ($- n 1) ($+ acc n)))))

;10
;20
;3
;15
;5
;4
;120
;15
;16
