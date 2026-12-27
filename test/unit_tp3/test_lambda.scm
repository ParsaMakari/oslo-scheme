;; Test 1 : lambda avec un paramètre
($println ((lambda (x) ($+ x 1)) 5))

;; Test 2 : lambda avec deux paramètres
($println ((lambda (x y) ($+ x y)) 3 4))

;; Test 3 : lambda sans paramètre
($println ((lambda () 42)))

;; Test 4 : lambda utilisant une variable extérieure
($println
  (let ((x 10))
    ((lambda (y) ($+ x y)) 5)))

;6
;7
;42
;15
