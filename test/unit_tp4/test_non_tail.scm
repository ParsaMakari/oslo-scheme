;; Test de recursion non terminale

(define (fact n)
  (if (= n 0)
      1
      (* n (fact (- n 1)))))

(println (fact 5))
(println (fact 10))

;120
;3628800
