;; Test 1 : évaluation d'une promesse
(define promesse
  (delay ($+ 10 20)))
($println (force promesse))

;; Test 2 : réutilisation d'une promesse
($println (force promesse))

;; Test 3 : promesse utilisant une variable extérieure
(define x 5)
(define promesse2
  (delay ($* x 3)))
($println (force promesse2))

;; Test 4 : delay n'évalue pas immédiatement l'expression
(define compteur 0)

(define promesse3
  (delay
    (begin
      (set! compteur ($+ compteur 1))
      compteur)))

($println compteur)

;; Test 5 : force déclenche l'évaluation
($println (force promesse3))

;30
;30
;15
;0
;1
