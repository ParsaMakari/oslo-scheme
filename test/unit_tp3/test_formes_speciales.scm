;; Test 1 : cond sélectionne la bonne clause
($println
  (cond
    (($< 5 3) 10)
    (($> 5 3) 20)
    (else 30)))

;; Test 2 : cond utilise else
($println
  (cond
    (($= 1 2) 10)
    (else 40)))

;; Test 3 : and retourne vrai si tout est vrai
($println (and #t #t #t))

;; Test 4 : and retourne faux si une expression est fausse
($println (and #t #f #t))

;; Test 5 : or retourne la première valeur vraie
($println (or #f #f 42 #t))

;; Test 6 : or retourne faux si tout est faux
($println (or #f #f #f))

;; Test 7 : begin retourne la dernière expression
($println (begin 10 20 30))

;; Test 8 : let* permet des définitions successives
($println
  (let* ((x 5)
         (y ($+ x 3)))
    ($* x y)))

;; Test 9 : letrec permet la récursion
($println
  (letrec
    ((fact
       (lambda (n)
         (if ($= n 0)
             1
             ($* n (fact ($- n 1)))))))
    (fact 5)))

;20
;40
;#t
;#f
;42
;#f
;30
;40
;120
