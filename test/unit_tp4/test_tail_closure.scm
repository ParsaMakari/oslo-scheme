;; Test des appels terminaux avec des fermetures

(define (make-adder x)
  (lambda (y)
    (+ x y)))

(define (apply-f f x)
  (f x))

(define add10 (make-adder 10))

(println (apply-f add10 5))
(println (apply-f add10 20))

;15
;30
