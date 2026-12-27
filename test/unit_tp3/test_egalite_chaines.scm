;; Test 1 : eq? sur deux symboles identiques
($println (eq? 'bonjour 'bonjour))

;; Test 2 : eq? sur deux symboles différents
($println (eq? 'bonjour 'salut))

;; Test 3 : eqv? sur deux entiers identiques
($println (eqv? 42 42))

;; Test 4 : eqv? sur deux entiers différents
($println (eqv? 42 43))

;; Test 5 : equal? sur deux listes de même contenu
(define liste1 (cons 1 (cons 2 '())))
(define liste2 (cons 1 (cons 2 '())))
($println (equal? liste1 liste2))

;; Test 6 : equal? sur deux listes différentes
(define liste3 (cons 1 (cons 3 '())))
($println (equal? liste1 liste3))

;; Test 7 : comparaison de chaînes identiques
($println (string=? "abc" "abc"))

;; Test 8 : comparaison de chaînes différentes
($println (string=? "abc" "abd"))

;; Test 9 : comparaison lexicographique
($println (string<? "abc" "abd"))

;; Test 10 : comparaison lexicographique inverse
($println (string>? "abd" "abc"))

;; Test 11 : conversion chaîne vers nombre
($println (string->number "123"))

;; Test 12 : conversion de chaîne invalide
($println (string->number "abc"))

;; Test 13 : conversion d'un entier en chaîne
(define str (number->string 456))
($println (string-length str))

;#t
;#f
;#t
;#f
;#t
;#f
;#t
;#f
;#t
;#t
;123
;#f
;3
