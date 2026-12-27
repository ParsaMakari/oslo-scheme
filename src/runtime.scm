(define heap-size (* 25 1024 1024))

(define half-heap (quotient heap-size 2))

(define linux-asm-header
  (list "    .text\n\n\n"
        "    .globl _start\n"
        "_start:\n"))

(define exit-routine
  (list " pop %rdi\n"          
        " movq $0, %rdi\n"
        " movq $60, %rax\n"    
        " syscall\n"))

(define nargs-error-routine
  (list "nargs_error:\n"
        " mov $1, %rax\n"                  
        " mov $2, %rdi\n"                  
        " lea nargs_msg(%rip), %rsi\n"
        " mov $nargs_msg_len, %rdx\n"
        " syscall\n"
        " mov $60, %rax\n"                
        " mov $1, %rdi\n"
        " syscall\n"
        " .section .rodata\n"
        "nargs_msg: .ascii \"error: wrong number of arguments\\n\"\n"
        "nargs_msg_len = . - nargs_msg\n"
        " .text\n"))

(define gc-entry-routine
  (list "gc_entry:\n"
        " movq %r10, _alloc_ptr(%rip)\n"
        " movq %rsp, _stack_ptr(%rip)\n"   ; before pushing rbx, so rbx is not scanned
        " push %rbx\n"
        " movq %rsp, %rbx\n"
        " and $-16, %rsp\n"                ;alignement 
        " call gc\n"
        " movq %rbx, %rsp\n"
        " pop %rbx\n"
        " movq _alloc_ptr(%rip), %r10\n"
        " ret\n"))

(define oom-error-routine
  (list "oom_error:\n"
        " mov $1, %rax\n"
        " mov $2, %rdi\n"
        " lea oom_msg(%rip), %rsi\n"
        " mov $oom_msg_len, %rdx\n"
        " syscall\n"
        " mov $60, %rax\n"
        " mov $1, %rdi\n"
        " syscall\n"
        " .section .rodata\n"
        "oom_msg: .ascii \"error: out of memory\\n\"\n"
        "oom_msg_len = . - oom_msg\n"
        " .text\n"))

(define globals-base 
  (list "   .globl _globals_base\n"
        "_globals_base: .quad 0\n"))

(define globals-end
  (list "   .globl _globals_end\n"
        "_globals_end: .quad 0\n"))

(define stack-ptr
  (list "   .globl _stack_ptr\n"
        "_stack_ptr: .quad 0\n"))

(define stack-base
  (list "   .globl _stack_base\n"
        "_stack_base: .quad 0\n"))

(define from-space-base
  (list "   .globl _fromspace_base\n"
        "_fromspace_base: .quad 0\n"))

(define from-space-end
  (list "   .globl _fromspace_end\n"
        "_fromspace_end: .quad 0\n"))

(define to-space-base
  (list "   .globl _tospace_base\n"
        "_tospace_base: .quad 0\n"))

(define to-space-end
  (list "   .globl _tospace_end\n"
        "_tospace_end: .quad 0\n"))

(define alloc-ptr
  (list "   .globl _alloc_ptr\n"
        "_alloc_ptr: .quad 0\n"))


(define memory-register-init
  (list " mov $" (number->string heap-size) ", %rax\n"
        " push %rax\n"
        " call mmap\n" ;heap allocation
        " mov %rax,%r10\n" ;ptr initalization
        ))

(define gc-init 
  (list "   movq %rsp,_stack_base(%rip)\n" ;; save stack ptr
        "   movq %r10, _fromspace_base(%rip)\n"
        "   lea " (number->string half-heap) "(%r10), %rax\n"
        "   movq %rax, _fromspace_end(%rip)\n"
        "   movq %rax, _tospace_base(%rip)\n"
        "   lea " (number->string heap-size) "(%r10), %rax\n"
        "   movq %rax, _tospace_end(%rip)\n"))









                            


                            
                            
