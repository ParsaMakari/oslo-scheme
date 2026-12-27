(define-macro double-once
  (lambda (expr)
    (let ((tmp (gensym)))
      (list 'let
            (list (list tmp expr))
            (list '+ tmp tmp)))))

(define compteur 0)

(println
  (let ((tmp 10))
    (double-once
      (begin
        (set! compteur (+ compteur 1))
        tmp))))

(println compteur)

;20
;1
