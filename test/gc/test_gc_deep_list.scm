;;large list has to survive many allocations 85 Mb
(define (iota-list n acc)
  (if (= n 0) acc (iota-list (- n 1) (cons n acc))))

(define (sum l acc)
  (if (null? l) acc (sum (cdr l) (+ acc (car l)))))

(define (garbage n)
  (if (> n 0)
      (begin (cons n n) (garbage (- n 1)))
      0))

(define big (iota-list 100000 '()))
(define other (map (lambda (x) (* x 2)) big))
(define rev (reverse big))
(garbage 5000000)
(println (sum big 0))
(println (sum other 0))
(println (car rev))

;5000050000
;10000100000
;100000
