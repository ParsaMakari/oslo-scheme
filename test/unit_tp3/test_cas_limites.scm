;; Test 1 : reverse d'une liste vide
($println (null? (reverse '())))

;; Test 2 : append avec une liste vide
($println
  (car (append '() (cons 5 '()))))

;; Test 3 : and sans argument
($println (and))

;; Test 4 : or sans argument
($println (or))

;; Test 5 : lambda retournant une autre lambda
(define ajouter
  (lambda (x)
    (lambda (y)
      ($+ x y))))

(define ajouter10 (ajouter 10))
($println (ajouter10 5))

;; Test 6 : fermeture avec état modifiable
(define compteur
  (let ((n 0))
    (lambda ()
      (set! n ($+ n 1))
      n)))

($println (compteur))

;; Test 7 : vérifier que l'état est conservé
($println (compteur))

;; Test 8 : appel direct d'une procédure retournée
($println
  (((lambda (x)
     (lambda (y)
       ($* x y)))
   3)
   4))

;#t
;5
;#t
;#f
;15
;1
;2
;12
