;; Test 1 : utilisation normale de la procédure globale +
($println (+ 2 3))

;; Test 2 : conserver une référence à l'ancienne procédure
(define ancienne-addition +)

;; Redéfinir + pour effectuer une multiplication
(set! + (lambda (x y) ($* x y)))

;; Test 3 : vérifier la nouvelle définition de +
($println (+ 2 3))

;; Test 4 : vérifier que la primitive $+ fonctionne toujours
($println ($+ 2 3))

;; Test 5 : l'ancienne procédure reste accessible
($println (ancienne-addition 2 3))

;5
;6
;5
;5
