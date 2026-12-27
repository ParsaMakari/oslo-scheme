;; Test 1 : reconnaissance d'un caractère
($println (char? #\a))

;; Test 2 : rejet d'une valeur non caractère
($println (char? 42))

;; Test 3 : conversion caractère vers entier
($println (char->integer #\A))

;; Test 4 : conversion entier vers caractère
($println (char->integer (integer->char 66)))

;; Test 5 : comparaison de deux caractères identiques
($println (char=? #\a #\a))

;; Test 6 : comparaison de deux caractères différents
($println (char<? #\a #\b))

;; Test 7 : reconnaissance d'un symbole
($println (symbol? 'bonjour))

;; Test 8 : rejet d'une valeur non symbole
($println (symbol? 123))

;; Test 9 : conversion chaîne vers symbole
(define sym (string->symbol "bonjour"))
($println (symbol? sym))

;; Test 10 : conversion symbole vers chaîne
(define str (symbol->string sym))
($println (string-length str))

;; Test 11 : vérifier la correspondance des symboles
($println (eq? sym 'bonjour))

;#t
;#f
;65
;66
;#t
;#t
;#t
;#f
;#t
;7
;#t
