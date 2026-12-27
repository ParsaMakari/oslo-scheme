(define-macro somme
  (lambda args
    (if (null? args)
        0
        (list '+ (car args)
              (cons 'somme (cdr args))))))

(println (somme))
(println (somme 5))
(println (somme 1 2 3 4))

;0
;5
;10
