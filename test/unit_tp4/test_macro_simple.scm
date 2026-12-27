(define-macro double
  (lambda (x)
    (list '+ x x)))

(println (double 5))
(println (double 21))

;10
;42
