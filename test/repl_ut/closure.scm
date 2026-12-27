(define add (lambda (x) (lambda (y) (+ x y))))
;#f
(define add1 (add 1))
;#f
(add1 87)
;88


