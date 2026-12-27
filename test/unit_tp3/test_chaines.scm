;; Test 1 : création d'une chaîne de longueur 4
(define s (make-string 4 #\a))
($println (string-length s))

;; Test 2 : lecture du premier caractère
($println (char->integer (string-ref s 0)))

;; Test 3 : lecture du dernier caractère
($println (char->integer (string-ref s 3)))

;; Test 4 : modification d'un caractère
(string-set! s 1 #\b)
($println (char->integer (string-ref s 1)))

;; Test 5 : vérifier que le premier caractère n'a pas changé
($println (char->integer (string-ref s 0)))

;; Test 6 : vérifier que s est une chaîne
($println (string? s))

;; Test 7 : vérifier qu'un entier n'est pas une chaîne
($println (string? 42))

;; Test 8 : création d'une chaîne vide
(define vide (make-string 0 #\a))
($println (string-length vide))

;4
;97
;97
;98
;97
;#t
;#f
;0
