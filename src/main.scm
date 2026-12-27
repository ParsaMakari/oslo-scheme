(include "read.scm")
(include "vm.scm")
(include "code_gen.scm")
(include "encodings.scm")
(include "io_routines.scm")
(include "runtime.scm")
(include "genconst.scm")
(include "expand.scm")

;; oslo/bin  
(define compiler-dir
  (path-directory (path-expand (car (command-line)))))

;; path = relative 
(define (from-compiler path)
  (path-expand path compiler-dir))

;; embedding lib and init
(define lib-source  (read-file-string (from-compiler "../src/lib.scm")))
(define init-source (read-file-string (from-compiler "../src/init.scm")))

;;applies (read) to port
(define (read-all-forms)
  (let loop ((forms '()))
    (let ((x (read)))
      (if (eof-object? x)
        (reverse forms)
        (loop (cons x forms))))))

(define (read-forms-from-string str)
  (with-input-from-string str read-all-forms))

(define (emit strs port)
  (for-each (lambda (s) (display s port)) strs))

(define (stdio-routines)
  (list (if uses-println println-routine '())
        (if uses-read-u8 read-u8-routine '())
        (if uses-write-u8 write-u8-routine '())))

;;writes the assembly "lines" to "port"
(define (write-asm lines port)
  (emit linux-asm-header port)
  (for-each (lambda (l) (emit l port)) lines)
  (emit exit-routine port)
  (for-each (lambda (r) (emit r port)) (stdio-routines)))

;;macro expansions
(define (expand-all expr)
  (cond
    ((not (pair? expr))
     expr)

    ((eq? (car expr) 'quote)
     expr)

    (else
     (let ((e (expand expr)))
       (if (not (eq? e expr))
           (expand-all e)
           (case (car expr)
             ((lambda)
              (cons 'lambda
                    (cons (cadr expr)
                          (map expand-all (cddr expr)))))
             ((let)
              (list 'let
                    (map (lambda (b)
                           (list (car b)
                                 (expand-all (cadr b))))
                         (cadr expr))
                    (expand-all (caddr expr))))
             ((define set!)
              (list (car expr)
                    (cadr expr)
                    (expand-all (caddr expr))))
             (else
              (map expand-all expr))))))))

;;compiler pipeline
;;read => expand => genconst => vm => code_gen
(define (compile-program lib-prog init-prog src-prog)
  (set! macros '())
  (let* ((lib-expanded (map expand-all lib-prog))
         (init-expanded (map expand-all init-prog))
         (src-expanded (map expand-all src-prog))
         (lib-lifted (map lift-constants lib-expanded))
         (init-lifted (map lift-constants init-expanded))
         (src-lifted (map lift-constants src-expanded))
         (no-const (append lib-lifted
                           (reverse const-code)
                           init-lifted
                           src-lifted))
         (vm-code (compile-all (map expand-all no-const))))
    (gen-x86 vm-code)))

(define (main)
  (write-asm (compile-program (read-forms-from-string lib-source)
                              (read-forms-from-string init-source)
                              (read-all-forms))
             (current-output-port))
  (force-output))

(main) ;program starts here
