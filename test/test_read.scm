(include "unit_tests.scm")
(include "../src/read.scm")

;; Test 1 : nombre positif
(assert
	(equal? (with-input-from-string "42" read) 42))
(display "Test 1 passed!")
(newline)

;; Test 2 : nombre négatif
(assert
	(equal? (with-input-from-string "-15" read) -15))
(display "Test 2 passed!")
(newline)

;; Test 3 : symbole 
(assert
        (equal? (with-input-from-string "bonjour" read) 'bonjour))
(display "Test 3 passed!")
(newline)

;; Test 4 : booléen vrai
(assert
        (equal? (with-input-from-string "#t" read) #t))
(display "Test 4 passed!")
(newline)

;; Test 5 : booléen faux 
(assert
        (equal? (with-input-from-string "#f" read) #f))
(display "Test 5 passed!")
(newline)

;; Test 6 : liste vide
(assert
        (equal? (with-input-from-string "()" read) '()))
(display "Test 6 passed!")
(newline)

;; Test 7 : liste simple 
(assert
        (equal? (with-input-from-string "(1 2 3)" read) '(1 2 3)))
(display "Test 7 passed!")
(newline)

;; Test 8 : liste imbriquée
(assert
        (equal? (with-input-from-string "(1 (2 3) 4)" read) '(1 (2 3) 4)))
(display "Test 8 passed!")
(newline)

;; Test 9 : expression arithmétique
(assert
        (equal? (with-input-from-string "(+ 2 3)" read) '(+ 2 3)))
(display "Test 9 passed!")
(newline)

;; Test 10 : espace avant une expression
(assert
        (equal? (with-input-from-string " 42" read) 42))
(display "Test 10 passed!")
(newline)

;; Test 11 : chaîne de cracatères
(assert
        (equal? (with-input-from-string "\"bonjour\"" read) "bonjour"))
(display "Test 11 passed!")
(newline)

;; Testn 12 : chaîne vide
(assert
        (equal? (with-input-from-string "\"\"" read) ""))
(display "Test 12 passed!")
(newline)

;; Test 13 : commentaire avant une expression
(assert
        (equal? (with-input-from-string "; commentaire\n42" read) 42))
(display "Test 13 passed!")
(newline)

;; Test 14 : expression avec une apostrophe
(assert
        (equal? (with-input-from-string "'x" read) '(quote x)))
(display "Test 14 passed!")
(newline)

;; Test 15 : fin du fichier 
(assert
        (eof-object? (with-input-from-string "" read)))
(display "Test 15 passed!")
(newline)

;; Test 16 : caractère
(assert
  (equal? (with-input-from-string "#\\a" read) #\a))
(display "Test 16 passed!")
(newline)

;; Test 17 : liste pointée
(assert
  (equal? (with-input-from-string "(1 . 2)" read) '(1 . 2)))
(display "Test 17 passed!")
(newline)

;; Test 18 : chaîne avec guillemet échappé
(assert
  (equal? (with-input-from-string "\"a\\\"b\"" read) "a\"b"))
(display "Test 18 passed!")
(newline)

;; Test 19 : vecteur litterale
(assert
  (equal? (with-input-from-string "#(1 2 3)" read) #(1 2 3)))
(display "Test 19 passed!")
(newline)

