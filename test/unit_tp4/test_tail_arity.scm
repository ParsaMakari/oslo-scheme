;; Test des appels terminaux avec des arites differentes

(define (f x)
  (g x 2 3))

(define (g a b c)
  (h (+ (+ a b) c)))

(define (h x)
  x)

(println (f 10))

;15
