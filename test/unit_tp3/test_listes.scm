;; Test 1 : création d'une paire
(define p (cons 10 20))
($println (car p))

;; Test 2 : récupération du deuxième élément
($println (cdr p))

;; Test 3 : modification du premier élément
(set-car! p 30)
($println (car p))

;; Test 4 : modification du deuxième élément
(set-cdr! p 40)
($println (cdr p))

;; Test 5 : création d'une liste
(define liste (cons 1 (cons 2 (cons 3 '()))))
($println (car liste))

;; Test 6 : accès au deuxième élément de la liste
($println (car (cdr liste)))

;; Test 7 : vérification d'une paire
($println (pair? liste))

;; Test 8 : vérification d'une liste vide
($println (null? '()))

;10
;20
;30
;40
;1
;2
;#t
;#t
