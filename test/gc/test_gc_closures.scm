;;Intensive closure allocation 100 Mb
(define (make-adder n) (lambda (x) (+ x n)))

(define (create-garbage n)
  (if (> n 0)
      (begin (make-adder n) (create-garbage (- n 1)))
      0))

(define add5 (make-adder 5))
(create-garbage 5000000)
(println (add5 10))

;15
