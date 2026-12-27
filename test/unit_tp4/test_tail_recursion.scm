;; Test de recursion terminale avce 100000 iterations

(define (count n acc)
  (if (= n 0)
      acc
      (count (- n 1) (+ acc 1))))

(println (count 1000000 0))

;1000000
