(include "unit_tests.scm")
(include "../src/code_gen.scm")

;; Test 1 : empiler un entier
(assert
  (equal? (vm->x86 '(push_lit 5))
          '(" push $" "40" "\n")))

;; Test 2 : empiler un booléen vrai
(assert
  (equal? (vm->x86 '(push_lit #t))
          '(" push $" "9" "\n")))

;; Test 3 : accéder à une varibale locale
(assert 
        (equal? (vm->x86 '(push_loc 2))
		'(" push " "16" "(%rsp)\n")))

;; Test 4 : addition
(assert 
        (equal? (vm->x86 '(add))
		'(" pop %rax\n"
		  " add %rax,(%rsp)\n")))
;; Test 5 : soustraction 
(assert 
        (equal? (vm->x86 '(sub))
		'(" pop %rax\n"
		  " sub %rax,(%rsp)\n")))

;; Test 6 : multiplication
(assert 
        (equal? (vm->x86 '(mul))
		'(" pop %rbx\n"
		  " pop %rax\n"
		  " sar $"
		  "3"
		  ",%rax\n"
		  " imul %rax,%rbx\n"
		  " push %rbx\n")))

;; Test 7 : saut inconditionnel
(assert 
        (equal? (vm->x86 '(jump fin))
		'(" jmp " "fin" "\n")))

;; Test 8 : création d'une étiquette
(assert 
        (equal? (vm->x86 '(label fin))
                '("fin" ":\n")))

;; Test 9 : appel de println
(set! uses-println #f)
(assert 
        (equal? (vm->x86 '(println))
		'(" mov (%rsp),%rax\n"
		  " call println\n")))
(assert uses-println)

;; Test 10 : générations de plusieurs interactions 
(assert
  (equal? (gen-x86 '((push_lit 2)
                     (push_lit 3)
                     (add)))
          '((" push $" "16" "\n")
            (" push $" "24" "\n")
            (" pop %rax\n"
             " add %rax,(%rsp)\n"))))

(display "All 10 code_gen.scm tests passed!")
(newline)
