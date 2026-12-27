(define fact (lambda (n) (if (= n 0) 1 (* n (fact (- n 1))))))
;#f
(fact 5)
;120
