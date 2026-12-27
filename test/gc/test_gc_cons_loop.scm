;;Intensive Pair allocation 100Mb
(define (garbage n)
  (if (> n 0)
      (begin (cons n n) (garbage (- n 1)))
      0))

(define (build n acc)
  (if (= n 0)
      acc
      (begin (garbage 3000) (build (- n 1) (cons n acc)))))

(define l (build 2000 '()))
(garbage 1000000)
(println (length l))
(println (car l))

;2000
;1
