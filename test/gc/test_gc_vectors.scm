;;Vector intensive allocations 150 MB

(define (create-garbage n)
  (if (> n 0)
      (begin (make-vector 100 n) (create-garbage (- n 1)))
      0))

(define keep (make-vector 10 7))
(vector-set! keep 3 42)
(create-garbage 200000)
(println (vector-ref keep 3))
(println (vector-length keep))

;42
;10
