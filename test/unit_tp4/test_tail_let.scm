;; Test des let imbriques en position terminale

(define (f x)
  (let ((a (+ x 1)))
    (let ((b (- x 1)))
      (let ((c (* a b)))
        (g c)))))

(define (g x)
  x)

(println (f 5))
(println (f 10))

;24
;99
