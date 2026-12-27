;; String intensive allocation 800 MB
(define (create-garbage n)
  (if (> n 0)
      (begin (make-string 200 #\a) (create-garbage (- n 1)))
      0))

(define s "hello world")
(create-garbage 500000)
(println s)
(println (string-length s))

;hello world
;11
