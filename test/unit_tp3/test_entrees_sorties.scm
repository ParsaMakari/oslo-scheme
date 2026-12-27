;; Test 1 : écrire deux octets ASCII
(write-u8 65)
(write-u8 66)
(newline)

;; Test 2 : écrire un caractère
(write-char #\C)
(newline)

;; Test 3 : lire un vecteur Scheme
(define v (read))
($println (vector-length v))

;; Test 4 : lire un élément du vecteur
($println (vector-ref v 1))

;AB
;C
;3
;20
