;;; FIB -- A classic benchmark, computes fib(n) inefficiently.

(define (fib n)
  (if (< n 2)
      n
      (+ (fib (- n 1))
         (fib (- n 2)))))

(println (fib 40))

;102334155
