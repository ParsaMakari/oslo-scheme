(define-macro double
  (lambda (x)
    (list '+ x x)))

(println (equal? '(double 5) '(double 5)))
(println (eq? (car '(double 5)) 'double))
(println (double 5))

;#t
;#t
;10
