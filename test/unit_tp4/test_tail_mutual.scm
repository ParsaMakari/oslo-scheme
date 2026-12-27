;; Test de recursion mutuelle terminale

(define (pair n)
  (if (= n 0)
      #t
      (impair (- n 1))))

(define (impair n)
  (if (= n 0)
      #f
      (pair (- n 1))))

(println (pair 1000000))
(println (impair 1000000))

;#t
;#f
