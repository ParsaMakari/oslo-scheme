(define-macro suite
  (lambda (f n acc)
    (list f
          (list '- n 1)
          (list '+ acc 1))))

(define (loop n acc)
  (if (= n 0)
      acc
      (suite loop n acc)))

(println (loop 1000000 0))

;1000000
