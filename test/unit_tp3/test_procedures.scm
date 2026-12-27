;; Test 1 : length retourne la taille d'une liste
(define liste (cons 1 (cons 2 (cons 3 '()))))
($println (length liste))

;; Test 2 : length sur une liste vide
($println (length '()))

;; Test 3 : append concatène deux listes
(define resultat
  (append (cons 1 (cons 2 '()))
          (cons 3 (cons 4 '()))))
($println (length resultat))

;; Test 4 : vérifier le dernier élément après append
($println (car (cdr (cdr (cdr resultat)))))

;; Test 5 : reverse inverse les éléments
(define inverse (reverse liste))
($println (car inverse))

;; Test 6 : vérifier le dernier élément après reverse
($println (car (cdr (cdr inverse))))

;; Test 7 : map applique une fonction à chaque élément
(define doubles
  (map (lambda (x) ($* x 2)) liste))
($println (car doubles))

;; Test 8 : vérifier le dernier résultat de map
($println (car (cdr (cdr doubles))))

;; Test 9 : member trouve un élément
($println (car (member 2 liste)))

;; Test 10 : member retourne #f si l'élément est absent
($println (member 9 liste))

;; Test 11 : assoc cherche une association
(define associations
  (cons (cons 1 100)
        (cons (cons 2 200) '())))
($println (cdr (assoc 2 associations)))

;; Test 12 : assoc retourne #f si la clé est absente
($println (assoc 3 associations))

;3
;0
;4
;4
;3
;1
;2
;6
;2
;#f
;200
;#f
