(include "unit_tests.scm")
(include "../src/vm.scm")

;; Test 1 : compilation d'un entier positif
(assert
	(equal? (comp-expr 5 '())
		'((push_lit 5))))
(display "Test 1 passed!")
(newline)

;; Test 2 : compilation d'un entier négatif
(assert
	(equal? (comp-expr -5 '())
		'((push_lit -5))))
(display "Test 2 passed!")
(newline)

;; Test 3 : compilation d'un boolean
(assert
	(equal? (comp-expr #t '())
		'((push_lit #t))))
(display "Test 3 passed!")
(newline)

;; Test 4 : compilation d'une addition
(assert
  (equal? (comp-expr '($+ 2 3) '())
          '((push_lit 2)
            (push_lit 3)
            (add))))
(display "Test 4 passed!")
(newline)

;; Test 5 : compilation d'une soustraction 
(assert
	(equal? (comp-expr '($- 2 3) '())
		'((push_lit 2)
		  (push_lit 3)
		  (sub))))
(display "Test 5 passed!")
(newline)

;; Test 6 : compilation d'une multiplication
(assert
	(equal? (comp-expr '($* 2 3) '())
		'((push_lit 2)
		  (push_lit 3)
		  (mul))))
(display "Test 6 passed!")
(newline)

;; Test 7 : compilation d'une division
(assert
	(equal? (comp-expr '($quotient 2 3) '())
		'((push_lit 2)
		  (push_lit 3)
		  (quotient))))
(display "Test 7 passed!")
(newline)

;; Test 8 : compilation du reste d'une division
(assert
	(equal? (comp-expr '($remainder 2 3) '())
		'((push_lit 2)
		  (push_lit 3)
		  (remainder))))
(display "Test 8 passed!")
(newline)

;; Test 9 : compilation de l'égalité
(assert
	(equal? (comp-expr '($= 2 3) '())
		'((push_lit 2)
		  (push_lit 3)
		  (eq))))
(display "Test 9 passed!")
(newline)

;; Test 10 : compilation de inférieur à 
(assert
        (equal? (comp-expr '($< 2 3) '())
                '((push_lit 2)
                  (push_lit 3)
                  (lt))))
(display "Test 10 passed!")
(newline)

;; Test 11 : compilation de supérieur à
(assert
        (equal? (comp-expr '($> 2 3) '())
                '((push_lit 2)
                  (push_lit 3)
                  (gt))))
(display "Test 11 passed!")
(newline)

;; Test 12 : compilation de inférieur ou égale à
(assert
        (equal? (comp-expr '($<= 2 3) '())
                '((push_lit 2)
                  (push_lit 3)
                  (le))))
(display "Test 12 passed!")
(newline)

;; Test 13 : compilation de supérieur ou égale à 
(assert
        (equal? (comp-expr '($>= 2 3) '())
                '((push_lit 2)
                  (push_lit 3)
                  (ge))))
(display "Test 13 passed!")
(newline)

;; Test 14 : compilation d'un if
(assert
	(equal? (comp-expr '(if #t 10 20) '())
		'((push_lit #t)
		  (jump_if_false else1)
		  (push_lit 10)
		  (jump end2)
		  (label else1)
		  (push_lit 20)
		  (label end2))))
(display "Test 14 passed!")
(newline)

;; Test 15 : compilation d'un let avec une variable
(assert
        (equal? (comp-expr '(let ((x 5)) x) '())
                '((push_lit 5)
                  (push_loc 0)
                  (nip))))
(display "Test 15 passed!")
(newline)

;; Test 16 : compilation d'un let avec plusieurs variables
(assert
  (equal? (comp-expr '(let ((x 5) (y 3)) ($+ x y)) '())
          '((push_lit 5)
            (push_lit 3)
            (push_loc 1)
            (push_loc 1)
            (add)
            (nip)
            (nip))))
(display "Test 16 passed!")
(newline)

;; Test 17 : compilation d'un let sans  variable
(assert
        (equal? (comp-expr '(let () 7) '())
                '((push_lit 7))))
(display "Test 17 passed!")
(newline)

;; Test 18 : compilation d'une expression imbriquée
(assert
        (equal? (comp-expr '($* ($+ 2 3) 4) '())
                '((push_lit 2)
                  (push_lit 3)
                  (add)
                  (push_lit 4)
                  (mul))))
(display "Test 18 passed!")
(newline)

;; Test 19 : compilation d'une lectur d'octet
(assert
        (equal? (comp-expr '($read-u8) '())
                '((read-u8))))
(display "Test 19 passed!")
(newline)

