(define-macro double
  (lambda (x)
    (list '+ x x)))

(define-macro quadruple
  (lambda (x)
    (list 'double (list 'double x))))

(println (quadruple 5))
(println (double (quadruple 3)))

;20
;24
