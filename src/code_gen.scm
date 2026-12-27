(import (_match))
(include "encodings.scm")
(include "runtime.scm")

;; used to generate routines for println and read-u8
(define uses-println #f)
(define uses-read-u8 #f)
(define uses-write-u8 #f)

;;verifies available memory and calls gc if necessary
;;used before instructions that perform memory allocation
;;end-code is a series of instructions after which %rax contains 
;;the %r10 + needed memory (new allocation pointer) 
(define (gc-check end-code)
  (let ((ok (get-new-label "gcok")))
    (append end-code
            (list " cmp _fromspace_end(%rip), %rax\n"
                  " jbe " ok "\n"
                  " call gc_entry\n")
            end-code
            (list " cmp _fromspace_end(%rip), %rax\n"
                  " ja oom_error\n"
                  ok ":\n"))))

(define (vm->x86 instr)
  (match instr

    ((push_lit ,val)    (let ((e (encoding val)))
                          (if (fits-imm32? e)
                              (list " push $" (number->string e) "\n")
                              (list " movabs $" (number->string e)", %rdx\n"
                                    " push %rdx\n"))))

    ((push_loc ,i)      (list " push " (number->string (* 8 i)) "(%rsp)\n"))

    ((pop_loc ,i)       (list " pop %rax\n"
                              " movq %rax, " (number->string (* 8 i)) "(%rsp)\n"))

    ((nip)              (list " pop %rax\n"
                              " mov %rax,(%rsp)\n"))

    ((add)              (list " pop %rax\n"
                              " add %rax,(%rsp)\n"))

    ((sub)              (list " pop %rax\n"
                              " sub %rax,(%rsp)\n"))
    
    ((mul)              (list " pop %rbx\n"
                              " pop %rax\n" 
                              " sar $" (number->string tag-bits) ",%rax\n"
                              " imul %rax,%rbx\n"
                              " push %rbx\n"))

    ((quotient)        (list  " pop %rbx\n"
                              " pop %rax\n"
                              " cqo\n"
                              " idiv %rbx\n"
                              " sal $"(number->string  tag-bits) ",%rax\n"
                              " push %rax\n"))


    ((remainder)       (list  " pop %rbx\n"
                              " pop %rax\n"
                              " cqo\n"
                              " idiv %rbx\n"
                              " push %rdx\n"))

    ((modulo)          (let ((done (get-new-label "modulo_end")))
                         (list " pop %rbx\n"
                               " pop %rax\n"
                               " cqo\n"
                               " idiv %rbx\n"
                               " test %rdx,%rdx\n"
                               " jz " done"\n"
                               " mov %rdx,%rax\n"
                               " xor %rbx,%rax\n"
                               " jns " done"\n"
                               " add %rbx, %rdx\n"
                               done":\n"
                               " push %rdx\n")))


    ((eq)              (list  " pop %rbx\n"
                              " pop %rax\n"
                              " cmp %rbx,%rax\n"
                              " sete %al\n"
                              " movzbq %al,%rax\n"
                              " lea 1(,%rax,8),%rax\n" ;tagging
                              " push %rax\n"))

    ((lt)               (list " pop %rbx\n"
                              " pop %rax\n"
                              " cmp %rbx,%rax\n"
                              " setl %al\n"
                              " movzbq %al,%rax\n"
                              " lea 1(,%rax,8),%rax\n"
                              " push %rax\n"))

    ((gt)               (list " pop %rbx\n"
                              " pop %rax\n"
                              " cmp %rbx,%rax\n"
                              " setg %al\n"
                              " movzbq %al,%rax\n"
                              " lea 1(,%rax,8),%rax\n"
                              " push %rax\n"))

    ((le)               (list " pop %rbx\n"
                              " pop %rax\n"
                              " cmp %rbx,%rax\n"
                              " setle %al\n"
                              " movzbq %al,%rax\n"
                              " lea 1(,%rax,8),%rax\n"
                              " push %rax\n"))

    ((ge)               (list " pop %rbx\n"
                              " pop %rax\n"
                              " cmp %rbx,%rax\n"
                              " setge %al\n"
                              " movzbq %al,%rax\n"
                              " lea 1(,%rax,8),%rax\n"
                              " push %rax\n"))

    ((eq?)              (list " pop %rbx\n"
                              " pop %rax\n"
                              " cmp %rbx,%rax\n"
                              " sete %al\n"
                              " movzbq %al,%rax\n"
                              " lea 1(,%rax,8),%rax\n" 
                              " push %rax\n"))

    ((number?)          (let ((done (get-new-label "done")))
                          (list " testb $7, (%rsp)\n"
                                " movq $9, (%rsp)\n"
                                " jz "done"\n"
                                " movq $1, (%rsp)\n"
                                done":\n"))) 

    ((char?)            (list " pop %rax\n"
                              " and $7,%rax\n"
                              " cmp $2,%rax\n"
                              " sete %al\n"
                              " movzbq %al,%rax\n"
                              " lea 1(,%rax,8),%rax\n"
                              " push %rax\n"))
     

    ((pair?)            (list " pop %rax\n"
                              " and $7,%rax\n"
                              " cmp $3,%rax\n"
                              " sete %al\n"
                              " movzbq %al,%rax\n"
                              " lea 1(,%rax,8),%rax\n"
                              " push %rax\n"))

    ((vector?)          (list " pop %rax\n"
                              " and $7,%rax\n"
                              " cmp $4,%rax\n"
                              " sete %al\n"
                              " movzbq %al,%rax\n"
                              " lea 1(,%rax,8),%rax\n"
                              " push %rax\n"))

    ((string?)          (list " pop %rax\n"
                              " and $7,%rax\n"
                              " cmp $5,%rax\n"
                              " sete %al\n"
                              " movzbq %al,%rax\n"
                              " lea 1(,%rax,8),%rax\n"
                              " push %rax\n"))

    ((symbol?)          (list " pop %rax\n"
                              " and $7,%rax\n"
                              " cmp $6,%rax\n"
                              " sete %al\n"
                              " movzbq %al,%rax\n"
                              " lea 1(,%rax,8),%rax\n"
                              " push %rax\n"))

    ((procedure?)       (list " pop %rax\n"
                              " and $7,%rax\n"
                              " cmp $7,%rax\n"
                              " sete %al\n"
                              " movzbq %al,%rax\n"
                              " lea 1(,%rax,8),%rax\n"
                              " push %rax\n"))

    ((integer->char)    (list " addq $2, (%rsp)\n"))

    ((char->integer)    (list " subq $2, (%rsp)\n"))

    ((cons)             (append (gc-check (list " lea 16(%r10), %rax\n"))
                          (list " pop %rax\n"
                              " pop %rdx\n"
                              " movq %rdx,0(%r10)\n"
                              " movq %rax,8(%r10)\n"
                              " lea 3(%r10), %rax\n"
                              " add $16,%r10\n"
                              " push %rax\n")))

    ((car)              (list  " pop %rax\n"
                               " push -3(%rax)\n")) ; -TAG(%rax)

    ((cdr)              (list " pop %rax\n"
                              " push 5(%rax)\n")) 

    ((set-car!)         (list " pop %rax\n" ; %rax = new value 
                              " pop %rdx\n"
                              " movq %rax,-3(%rdx)\n"
                              " push $1\n"))


    ((set-cdr!)         (list " pop %rax\n"
                              " pop %rdx\n"
                              " movq %rax,5(%rdx)\n"
                              " push $1\n")) 

    ((make-string)      (append (gc-check 
                                  (list " mov 8(%rsp), %rax\n"
                                        " lea 16(%r10,%rax), %rax\n"))
                          (let ((loop (get-new-label "strloop"))
                              (done (get-new-label "strdone"))
                              (nonempty (get-new-label "strnonempty")))
                            (list " pop %rax\n"
                                  " pop %rdx\n"
                                  " movq %rdx,(%r10)\n"
                                  " lea 5(%r10), %rcx\n"
                                  " lea 8(%r10), %r8\n"
                                  " lea 8(%r10,%rdx), %r10\n"
                                  loop ":\n"
                                  " cmp %r10,%r8\n"
                                  " je " done "\n"
                                  " mov %rax,(%r8)\n"
                                  " add $8,%r8\n"
                                  " jmp " loop "\n"
                                  done ":\n"
                                  " test %rdx,%rdx\n"  ;;empty strings get 2 slot (for gc)
                                  " jnz " nonempty"\n"
                                  " movq $0, (%r10)\n"
                                  " add $8, %r10\n"
                                  nonempty ":\n"
                                  " push %rcx\n"))))


    ((string-length)    (list " pop %rax\n"
                              " push -5(%rax)\n"))

    ((string-ref)       (list " pop %rax\n"
                              " pop %rdx\n"
                              " push 3(%rdx,%rax)\n"))

    ((string-set!)      (list " pop %rax\n"
                              " pop %rdx\n"
                              " pop %rcx\n"
                              " movq %rax,3(%rcx,%rdx)\n"
                              " push $1\n"))

    ((make-vector)      (append (gc-check 
                                  (list " mov 8(%rsp), %rax\n"
                                        " lea 16(%r10,%rax), %rax\n"))
                          (let ((loop (get-new-label "vecloop"))
                              (done (get-new-label "vecdone"))
                              (nonempty (get-new-label "vecnonempty")))
                            (list " pop %rax\n"
                                  " pop %rdx\n"
                                  " movq %rdx,(%r10)\n"
                                  " lea 4(%r10), %rcx\n"
                                  " lea 8(%r10), %r8\n"
                                  " lea 8(%r10,%rdx), %r10\n"
                                  loop ":\n"
                                  " cmp %r10,%r8\n"
                                  " je " done "\n"
                                  " mov %rax,(%r8)\n"
                                  " add $8,%r8\n"
                                  " jmp " loop "\n"
                                  done ":\n"
                                  " test %rdx,%rdx\n"
                                  " jnz " nonempty"\n"
                                  " movq $0,(%r10)\n"
                                  " add $8,%r10\n"
                                  nonempty ":\n"
                                  " push %rcx\n"))))

    ((vector-ref)       (list " pop %rax\n"
                              " pop %rdx\n"
                              " push 4(%rdx,%rax)\n"))

    ((vector-set!)      (list " pop %rax\n"
                              " pop %rdx\n"
                              " pop %rcx\n"
                              " movq %rax,4(%rcx,%rdx)\n"
                              " push $1\n"))

    ((vector-length)    (list " pop %rax\n"
                              " push -4(%rax)\n"))

    ((symbol->string)   (append (gc-check 
                            (list " mov (%rsp), %rax\n"
                                  " mov -6(%rax), %rax\n"
                                  " lea 16(%r10,%rax), %rax\n"))
                          (let ((loop (get-new-label "ss_loop"))
                              (end (get-new-label  "ss_end"))
                              (nonempty (get-new-label "ssnonempty")))
                          (list " pop %rax\n"
                                " movq %r10,%rdx\n"
                                " movq -6(%rax), %rcx\n"
                                " movq %rcx, (%rdx)\n"
                                " add $8, %r10\n"
                                loop":\n"
                                " test %rcx,%rcx\n"
                                " jz "end"\n"
                                " sub $8, %rcx\n"
                                " movq 2(%rax),%rbx\n"
                                " movq %rbx,(%r10)\n"
                                " add $8, %rax\n"
                                " add $8, %r10\n"
                                " jmp " loop"\n"
                                end ":\n"
                                " lea 8(%rdx),%rsi\n"
                                " cmp %rsi, %r10\n"
                                " jne " nonempty"\n"
                                " movq $0,(%r10)\n"
                                " add $8,%r10\n"
                                nonempty ":\n"
                                " add $5, %rdx\n"
                                " push %rdx\n"))))

    ((string-sym=?)     (let ((loop (get-new-label "ss_loop"))
                            (fail (get-new-label "ss_fail"))
                            (end  (get-new-label "ss_end")))
                          (list " popq %rax\n"            ; rax = string 
                                " popq %rdx\n"            ; rdx = symbol
                                " movq -5(%rax), %rcx\n"  ; rcx = string length
                                " cmpq -6(%rdx), %rcx\n"  
                                " jne " fail "\n"
                                loop ":\n"
                                " test %rcx, %rcx\n"     
                                " jz " end "\n"
                                " movq 3(%rax), %rsi\n"   
                                " cmpq 2(%rdx), %rsi\n"   
                                " jne " fail "\n"
                                " add $8, %rax\n"
                                " add $8, %rdx\n"
                                " sub $8, %rcx\n"
                                " jmp " loop "\n"
                                fail ":\n"
                                " pushq $1\n"             
                                " jmp " end "_out\n"
                                end ":\n"
                                " pushq $9\n"          
                                end "_out:\n")))

    ((make-symbol)      (append (gc-check (list " mov (%rsp), %rax\n"
                        " mov -5(%rax), %rax\n"
                        " lea 16(%r10,%rax), %rax\n"))
                          (let ((loop   (get-new-label "ms_loop"))
                              (copied (get-new-label "ms_copied"))
                              (nonempty (get-new-label "msnonempty")))
                          (list " popq %rax\n"             ; rax = string
                                " movq %r10, %rdx\n"       ; rdx = new object
                                " movq -5(%rax), %rcx\n"   ; rcx = byte length
                                " movq %rcx, (%rdx)\n"     ; header
                                " add $8, %r10\n"
                                loop ":\n"
                                " test %rcx, %rcx\n"
                                " jz " copied "\n"
                                " movq 3(%rax), %rsi\n"
                                " movq %rsi, (%r10)\n"
                                " add $8, %rax\n"
                                " add $8, %r10\n"
                                " sub $8, %rcx\n"
                                " jmp " loop "\n"
                                copied ":\n"
                                " lea 8(%rdx),%rsi\n"
                                " cmp %rsi, %r10\n"
                                " jne " nonempty "\n"
                                " movq $0,(%r10)\n"
                                " add $8,%r10\n"
                                nonempty ":\n"
                                " add $6, %rdx\n"          ; tag 6 = symbol
                                " pushq %rdx\n"))))

    ((read-u8)          (set! uses-read-u8 #t)
                        (list " call read_u8\n" ;returns the tagged byte in %rax
                              " push %rax\n"))

    ((write-u8)         (set! uses-write-u8 #t)
                        (list " pop %rdi\n"
                              " call write_u8\n"
                              " push $1\n"))

    ((println)         (set! uses-println #t)
                       (list " mov (%rsp),%rax\n"
                             " call println\n"))
    
    ((jump_if_false ,label) (list " pop %rax\n"
                                  " cmp $" (number->string (encoding #f)) ", %rax\n"
                                  " je " (symbol->string label) "\n"))


    ((jump ,target)	(if (symbol? target)
			      (list " jmp " (symbol->string target) "\n")
			      (list " mov $" target", %rax\n"
				    " mov 8(%rsp), %rdi\n"
				    " jmp *1(%rdi)\n")))

    ((label ,name)      (list (symbol->string name) ":\n"))

    ((push_glo ,name)   (list " push glo_"(mangle name)"\n"))
    
    ((call ,nargs)      (let ((return (get-new-label "return")))
                          (list " mov (%rsp), %rdi\n"
                                " lea " return"(%rip), %rax\n"
                                " pushq %rax\n"
                                " mov $"nargs", %rax\n"
                                " jmp *1(%rdi)\n"
                                " .align 8\n"
                                return":\n")))

    ((ret ,i ,n)        (list " mov 8*"i"(%rsp), %rdi\n"
                              " mov (%rsp), %rax\n"
                              " add $8*("(+ n 1)"), %rsp\n"
                              " push %rax\n"
                              " jmp *%rdi\n"))

    ((push_proc ,lab)   (list " lea "(mangle lab)"(%rip), %rax\n"
                              " push %rax\n"))

    ((push_ra ,lab)	(list " lea "(mangle lab)"(%rip), %rax\n"
			      " push %rax\n"))

    ((retaddr ,lab)	(list " .align 8\n"(mangle lab)":\n"))

    ((move ,k ,n)	(append (let loop ((i (- k 1)))
			      (if (< i 0)
				'()
				(append (list "mov " (* i 8) "(%rsp), %rax\n"
					      "mov %rax, " (* (+ i n) 8) "(%rsp)\n")
					(loop (- i 1)))))
			(list " add $" (* n 8) ", %rsp\n")))

    ((pop_glo ,name)    (list " pop glo_"(mangle name)"\n"))

    ((proc ,lab ,nprms) (list " .align 8\n"
                              " .byte 0,0,0,0,0,0,0\n"
                              (mangle lab)":\n"
                              " cmp $"nprms", %rax\n"
                              " jnz nargs_error\n"))

    ((push_free ,i)     (list " popq %rdi\n"
                              " pushq " (+ (* 8 (+ i 1)) 1) "(%rdi)\n"))

    ((pop_free ,i)      (list " popq %rdi\n"
                              " popq " (+ (* 8 (+ i 1)) 1) "(%rdi)\n"))

    ((close ,nfree)     (append (gc-check (list " lea " (* 8 (+ nfree 2)) "(%r10), %rax\n"))
                          (append
                          (list " movq $" (encoding (+ nfree 1)) ", (%r10)\n")
                          (let loop ((i (- nfree 1)))
                            (if (< i 0)
                                '()
                                (append (list " popq " (* 8 (+ i 2)) "(%r10)\n")
                                        (loop (- i 1)))))
                          (list " popq 8(%r10)\n"
                                " push %r10\n"
                                " addq $7, (%rsp)\n"
                                " addq $" (* 8 (+ nfree 2)) ", %r10\n"))))

    ((start-main)       linux-asm-header)

    ((end-main)         exit-routine)

    ((init-mem)         memory-register-init)
    
    ((gc-init)          gc-init)

    ((data-section)     (list " .data\n"))

    ((globals-base)     globals-base)
    
    ((globals-end)       globals-end)

    ((alloc-ptr)        alloc-ptr)

    ((stack-ptr)        stack-ptr)

    ((stack-base)       stack-base)

    ((from-space-base)   from-space-base)

    ((from-space-end)     from-space-end)
    
    ((to-space-base)    to-space-base)

    ((to-space-end)     to-space-end)

    ((global ,label)    (list " glo_"(mangle label)": .quad 0\n"))

    ((nargs-error)       nargs-error-routine)

    ((gc-entry)         gc-entry-routine)

    ((mem-error)        oom-error-routine)


    (,_ (error "unknown instruction" _))))


(define (gen-x86 code)
  (fold append (map vm->x86 code) '()))

;;utility function to generate labels
(define count 0)
(define (get-new-label str)
  (begin 
    (set! count (+ count 1))
    (string-append str (number->string count))))

;;Vm labels => valid x86 labels
(define (mangle name)
  (apply string-append
         (map (lambda (c)
                (if (char-alphabetic? c)
                  (string c)
                  (string-append "_"
                                 (number->string
                                   (char->integer c)
                                   16)
                                 "_")))
              (string->list (if (symbol? name) (symbol->string name) name)))))
