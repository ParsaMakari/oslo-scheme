(define tag-bits 3)

(define (encoding val)
  (cond ((number? val) (* 8 val))
        ((char? val) (+ (* 8 (char->integer val)) 2))
        ((eq? val #f) 1)
        ((eq? val #t) 9)
        ((eq? val '()) 17) ; empty list represented with same type as bool   
        (else (error "unsupported value" val))))

;;Used to determine wheter code_gen can push litteral
(define (fits-imm32? n)
  (and (>= n -2147483648) (<= n 2147483647)))


