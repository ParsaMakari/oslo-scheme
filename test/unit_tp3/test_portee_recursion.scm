;; Test 1 : masquage d'une variable globale par une variable locale
(define x 100)

($println
  (let ((x 20))
    x))

;; Test 2 : la variable globale reste inchangée
($println x)

;; Test 3 : récursion mutuelle
(define pair-nombre?
  (lambda (n)
    (if ($= n 0)
        #t
        (impair-nombre? ($- n 1)))))

(define impair-nombre?
  (lambda (n)
    (if ($= n 0)
        #f
        (pair-nombre? ($- n 1)))))

($println (pair-nombre? 6))

;; Test 4 : deuxième procédure récursive
($println (impair-nombre? 7))

;; Test 5 : récursion avec une fermeture
(define puissance
  (lambda (base)
    (letrec
      ((calcul
         (lambda (n)
           (if ($= n 0)
               1
               ($* base (calcul ($- n 1)))))))
      calcul)))

(define puissance2 (puissance 2))
($println (puissance2 5))

;20
;100
;#t
;#t
;32
