;; Compteur permettant de détecter les effets de bord
(define compteur 0)

;; Test 1 : and s'arrête dès qu'il rencontre #f
($println
  (and #f
       (begin
         (set! compteur 1)
         #t)))

;; Test 2 : vérifier que l'expression suivante n'a pas été exécutée
($println compteur)

;; Test 3 : or s'arrête dès qu'il rencontre une valeur vraie
($println
  (or #t
      (begin
        (set! compteur 2)
        #f)))

;; Test 4 : vérifier que l'expression suivante n'a pas été exécutée
($println compteur)

;; Test 5 : and retourne la dernière valeur si tout est vrai
($println (and #t 7))

;; Test 6 : or retourne la première valeur vraie
($println (or #f 8))

;#f
;0
;#t
;0
;7
;8
