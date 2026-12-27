;; Test 1 : modulo avec deux nombres positifs
($println (modulo 17 5))

;; Test 2 : modulo avec un nombre négatif
($println (modulo -17 5))

;; Test 3 : remainder avec un nombre négatif
($println (remainder -17 5))

;; Test 4 : number? reconnaît un entier
($println (number? 42))

;; Test 5 : number? rejette un booléen
($println (number? #t))

;; Test 6 : procedure? reconnaît une lambda
($println (procedure? (lambda (x) x)))

;; Test 7 : procedure? rejette un entier
($println (procedure? 10))

;; Test 8 : boolean? reconnaît #f
($println (boolean? #f))

;; Test 9 : boolean? rejette un entier
($println (boolean? 0))

;; Test 10 : char<=? avec deux caractères égaux
($println (char<=? #\a #\a))

;; Test 11 : char>? avec deux caractères différents
($println (char>? #\b #\a))

;; Test 12 : char>=? avec deux caractères égaux
($println (char>=? #\b #\b))

;; Test 13 : string<=? avec deux chaînes égales
($println (string<=? "abc" "abc"))

;; Test 14 : string>=? avec deux chaînes différentes
($println (string>=? "abd" "abc"))

;2
;3
;-2
;#t
;#f
;#t
;#f
;#t
;#f
;#t
;#t
;#t
;#t
;#t
