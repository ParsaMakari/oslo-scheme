(import (_match))

;; Counter used to generate unique labels for control flow.
(define label-count 0) 

;; Returns a fresh label symbol starting with the string pref,
(define (gen-label pref)
  (begin
    (set! label-count (+ label-count 1))
    (string->symbol
      (string-append pref (number->string label-count)))))


;; Returns a list of n (nip) instructions. 
(define (nip-gen n)
  (let ((code '()))
    (letrec ((loop (lambda (i)
                   (if (> i 0)
                     (begin
                     (set! code (append code '((nip))))
                     (loop (- i 1)))))))
      (loop n))
    code))

(define globals '())

(define (add-global! var)
  (if (not (memq var globals))
      (set! globals (cons var globals))))

(define (global? var)
  (memq var globals))

(define procs '())

;; Unique identifier for the return address
(define ra (gensym))

(define (add-proc! code)
  (set! procs (cons code procs)))

;; Compiles the AST into a list of VM instructions.
;; cte describes the stack when the generated code starts running.
(define (comp-expr ast cte #!optional (context 'push))
  (define (send)
	(if (eq? context 'tail)
		(list (list 'ret
			(+ 1 (index-of ra cte))
			(length cte)))
		'()))

  (match ast

         (,var when (symbol? var)
            (let ((s (self-entry cte)))
             (append
	      (cond
                ((member var cte)
                 (let ((i (- (length cte) (length (member var cte)))))
                   (list (list 'push_loc i))))
                ((and s (memq var (cdr s)))
                 (list (list 'push_loc (index-of s cte))
                       (list 'push_free (index-of var (cdr s)))))
                ((global? var)
                 (list (list 'push_glo var)))
                (else
                  (error "Unbound variable" var)))
	      (send))))

         ((,op) when (member op arity-0-prims)
            (append (list (op->instr op))
		    (send)))

         ((,op ,opnd) when (member op arity-1-prims)
            (append (comp-expr opnd cte 'push)
                    (list (op->instr op))
		     (send)))

         ((,op ,opnd1 ,opnd2) when (member op arity-2-prims) 
            (append (comp-expr opnd1 cte 'push)
                    (comp-expr opnd2 (cons #t cte) 'push)
                    (list (op->instr op))
		    (send)))
         
         ((,op ,opnd1 ,opnd2 ,opnd3) when (member op arity-3-prims)
           (append (comp-expr opnd1 cte 'push)
                   (comp-expr opnd2 (cons #t cte) 'push)
                   (comp-expr opnd3 (cons #t (cons #t cte)) 'push)
                   (list (op->instr op))
		   (send)))

         (,val when (or (null? val) (number? val) (boolean? val) (char? val)) 
            (append (list (list 'push_lit val))
		(send)))

         ((let ,bindings ,exp) when (list? bindings)
          (let loop 
            ((bs bindings)
             (bs-env cte)
             (exp-env cte)
             (code `()))
            (if (null? bs)
              (append code
                      (comp-expr exp exp-env context)
                      (if (or (eq? context 'tail)
			      (null? bindings))
                        '()
                        (nip-gen (length bindings))))
                (let ((b (car bs)))
                  (loop (cdr bs)
                        (cons #t bs-env)
                        (cons (car b) exp-env)
                        (append code (comp-expr (cadr b) bs-env 'push)))))))
            
         ((if ,c ,t ,f)
          (let ((else-label (gen-label "else")) (end-label (gen-label "end")))
            (append
              (comp-expr c cte 'push)
              (list (list 'jump_if_false else-label))
              (comp-expr t cte context)
	      (if (eq? context 'tail)
		'()
                (list (list 'jump end-label)))
              (list (list 'label else-label))
              (comp-expr f cte context)
	      (if (eq? context 'tail)
		'()
                      (list (list 'label end-label))))))

         ((lambda ,params ,body) 
          (let* ((s (self-entry cte))
                 (fvs (filter (lambda (v)
                                (or (member v cte)
                                    (and s (memq v (cdr s)))
                                    (not (global? v))))
                              (free-vars `(lambda ,params ,body))))
                 (label (gen-label "lam"))
                 (nparams (length params))
                 (lambda-env (cons ra (cons (cons 'self fvs) (reverse params)))))
            (add-proc! (append (list (list 'proc label nparams))
                               (comp-expr body lambda-env 'tail)))
            (append (list (list 'push_proc label))
                    (let loop ((vs fvs) (env (cons #t cte)) (code '()))
                      (if (null? vs)
                          code
                          (loop (cdr vs)
                                (cons #t env)
                                (append code (comp-expr (car vs) env 'push)))))
                    (list (list 'close (length fvs)))
		    (send))))


         ((define ,name ,value) when (symbol? name)
            (begin
              (add-global! name)
              (append (comp-expr value cte)
              (list (list 'pop_glo name)))))

         ((set! ,var ,val)
	  (append
           (cond
            ((member var cte)
             (let ((i (- (length cte) (length (member var cte)))))
               (append (comp-expr val cte 'push)
                       (list (list 'pop_loc i))
                       (list (list 'push_lit #f)))))
            ((memq var globals)
             (append (comp-expr val cte 'push)
                     (list (list 'pop_glo var))
                     (list (list 'push_lit #f)))) ;; dummy return value 
            (else   (error "Cannot assign to undefined variable" var)))
	 (send)))

         ((,func . ,args) ; function calls
          (let ((nargs (length args)))
            (let loop ((largs args) (env cte) (code '()))
              (if (null? largs)
                  (append code
                          (comp-expr func env 'push)
                          (if (eq? context 'tail)
				(list (list 'push_loc
					(+ (index-of ra cte) nargs 1))
				      (list 'move (+ nargs 2) (length cte))
				      (list 'jump nargs))
				(let ((lab (gen-label "return")))
				     (list (list 'push_ra lab)
					   (list 'jump nargs)
					   (list 'retaddr lab)))))
                  (loop 
                    (cdr largs) 
                    (cons #t env)
                    (append code (comp-expr (car largs) env 'push)))))))

         (,_
           (error "Unknown expression kind" ast))))

(define (compile-all forms)
  (set! globals '())
  (set! procs '())
  (for-each (lambda (form)
              (if (and (pair? form) (eq? (car form) 'define) (symbol? (cadr form)))
                  (add-global! (cadr form))))
            forms)
  (let ((main-prog (apply append
                          (map (lambda (form)
                                 (comp-expr (assignement-conversion form '()) '()))
                               forms))))
    (append (list (list 'start-main))
            (list (list 'init-mem))
            (list (list 'gc-init))
            main-prog
            (list (list 'end-main))
            (apply append (reverse procs))
            (list (list 'nargs-error))
            (list (list 'gc-entry))
            (list (list 'mem-error))
            (list (list 'data-section))
            (list (list 'alloc-ptr))
            (list (list 'to-space-base))
            (list (list 'to-space-end))
            (list (list 'from-space-base))
            (list (list 'from-space-end))
            (list (list 'stack-base))
            (list (list 'stack-ptr))
            (list (list 'globals-base))
            (map (lambda (name) (list 'global name))
                 (reverse globals))
            (list (list 'globals-end)))))

(define (op->instr op)
  (case op
    ;; arithmetic
    (($+) '(add))
    (($-) '(sub))
    (($*) '(mul))
    (($quotient) '(quotient))
    (($remainder) '(remainder))
    (($modulo) '(modulo))

    ;; comparisons
    (($=) '(eq))
    (($<) '(lt))
    (($>) '(gt))
    (($<=) '(le))
    (($>=) '(ge))

    ;; numbers and chars
    (($number?) '(number?))
    (($integer->char) '(integer->char))
    (($char->integer) '(char->integer))
    (($char?) '(char?))

    ;; I/O
    (($write-u8) '(write-u8))
    (($read-u8)  '(read-u8))
    (($println)  '(println))

    ;; strings
    (($make-string) '(make-string))
    (($string-ref) '(string-ref))
    (($string-set!) '(string-set!))
    (($string-length) '(string-length))
    (($string?) '(string?))

    ;; vectors
    (($make-vector) '(make-vector))
    (($vector-ref) '(vector-ref))
    (($vector-set!) '(vector-set!))
    (($vector-length) '(vector-length))
    (($vector?) '(vector?))

    ;; symbols
    (($symbol->string) '(symbol->string))
    (($symbol?) '(symbol?))

    ;; pairs
    (($cons) '(cons))
    (($car) '(car))
    (($cdr) '(cdr))
    (($set-car!) '(set-car!))
    (($set-cdr!) '(set-cdr!))
    (($pair?) '(pair?))

    ;; procedures and identity
    (($procedure?) '(procedure?))
    (($eq?) '(eq?))


    ;;symbol table lookup builtins
    (($_string-sym=?)     '(string-sym=?))
    (($_make-symbol)     '(make-symbol))

    (else (error "Unknown operator" op))))

;;association list with primitives and their arity
(define primitives
  '(;; arithmetic
    ($+ . 2)
    ($- . 2)
    ($* . 2)
    ($quotient . 2)
    ($remainder . 2)
    ($modulo . 2)

    ;; comparisons
    ($= . 2)
    ($< . 2)
    ($> . 2)
    ($<= . 2)
    ($>= . 2)

    ;; numbers and chars
    ($number? . 1)
    ($integer->char . 1)
    ($char->integer . 1)
    ($char? . 1)

    ;; I/O
    ($write-u8 . 1)
    ($read-u8 . 0)
    ($println . 1)

    ;; strings
    ($make-string . 2)
    ($string-ref . 2)
    ($string-set! . 3)
    ($string-length . 1)
    ($string? . 1)

    ;; vectors
    ($make-vector . 2)
    ($vector-ref . 2)
    ($vector-set! . 3)
    ($vector-length . 1)
    ($vector? . 1)

    ;; symbols
    ($symbol->string . 1)
    ($symbol? . 1)

    ;; pairs
    ($cons . 2)
    ($car . 1)
    ($cdr . 1)
    ($set-car! . 2)
    ($set-cdr! . 2)
    ($pair? . 1)

    ;; procedures and identity
    ($procedure? . 1)
    ($eq? . 2)

    ;;symbol table buitlins
    ($_string-sym=? . 2)
    ($_make-symbol . 1)))



;;==== utility functions ====== 

;;primitives classifier by arity
(define (primitives-with-arity n lst)
  (if (null? lst)
      '()
      (if (= (cdr (car lst)) n)
          (cons (car (car lst)) (primitives-with-arity n (cdr lst)))
          (primitives-with-arity n (cdr lst)))))

(define arity-0-prims (primitives-with-arity 0 primitives))

(define arity-1-prims (primitives-with-arity 1 primitives))

(define arity-2-prims (primitives-with-arity 2 primitives))

(define arity-3-prims (primitives-with-arity 3 primitives))


(define (free-vars expr)
  (match expr
    (,x when (and (symbol? x) (assq x primitives)) ;;primitives != free-vars
     '())                                   

    (,x when (symbol? x)
     (list x))

    ((lambda ,params ,body)
     (diff (free-vars body) params))

    ((if ,c ,t ,e)
     (union (free-vars c) (union (free-vars t) (free-vars e))))

    ((let ,bindings ,body) when (list? bindings)
     (union (apply union (map (lambda (b) (free-vars (cadr b))) bindings))
            (diff (free-vars body) (map car bindings))))

    ((set! ,var ,val)
     (union (list var) (free-vars val)))

    ((,func . ,args)
     (apply union (map free-vars (cons func args))))

    (,_
     '())))

(define (union . lists)
  (define (union2 a b)
    (cond ((null? a) b)
          ((memq (car a) b) (union2 (cdr a) b))
          (else (cons (car a) (union2 (cdr a) b)))))
  (if (null? lists)
      '()
      (union2 (car lists) (apply union (cdr lists)))))

(define (diff a . others)
  (let ((remove (apply union others)))
    (let loop ((a a))
      (cond ((null? a) '())
            ((memq (car a) remove) (loop (cdr a)))
            (else (cons (car a) (loop (cdr a))))))))

(define (index-of var lst)
  (define (index-of2 acc var lst)
    (cond
      ((null? lst) #f)
      ((eq? var (car lst)) acc)
      (else (index-of2 (+ acc 1) var (cdr lst)))))
  (index-of2 0 var lst))

(define (self-entry cte)
  (cond ((null? cte) #f)
        ((and (pair? (car cte)) (eq? (caar cte) 'self)) (car cte))
        (else (self-entry (cdr cte)))))

;;utility function for the assignement conversion
(define (mut-vars expr)
  (match expr
    ((lambda ,params ,body) (diff (mut-vars body) params))
    ((let ,bindings ,body) when (pair? bindings)
     (union (apply union (map (lambda (b) (mut-vars (cadr b))) bindings))
            (diff (mut-vars body) (map car bindings))))
    ((if ,test ,e1 ,e2)     (union (mut-vars test) (mut-vars e1) (mut-vars e2)))
    ((set! ,var ,e1)        (union (mut-vars e1) (list var)))
    ((,func . ,args)        (apply union (map mut-vars(cons func args))))
    (,_                     '())))

(define (intersect a b) (diff a (diff a b)))

(define (wrap var)
  (string->symbol (string-append "_" (symbol->string var))))

(define (assignement-conversion expr wrapped)
  (match expr
    (,var when (symbol? var)
      (if (memq var wrapped) 
          `($car ,(wrap var))
           var))
    ((set! ,var ,val)
     (if (memq var wrapped)
         `($set-car! ,(wrap var) ,(assignement-conversion val wrapped))
         `(set! ,var ,(assignement-conversion val wrapped))))

    ((let ,params ,body) when (pair? params)
     (let* ((names (map car params))
            (mtv   (intersect names (mut-vars body)))
            (inner (union mtv (diff wrapped names))))
       `(let ,(map (lambda (b)
                     (let ((v (assignement-conversion (cadr b) wrapped)))
                       (if (memq (car b) mtv)
                           `(,(wrap (car b)) ($cons ,v #f))
                            `(,(car b) ,v))))
                   params)
          ,(assignement-conversion body inner))))
    ((lambda ,params ,body)
     (let* ((mtv (intersect params (mut-vars body)))
            (inner (union mtv (diff wrapped params)))
            (ac-body (assignement-conversion body inner)))
       (if (null? mtv)
           `(lambda ,params ,ac-body)
           `(lambda ,params
              (let ,(map (lambda (p) `(,(wrap p) ($cons ,p #f))) mtv)
                ,ac-body)))))
    ((if ,c ,t ,f)
     `(if ,(assignement-conversion c wrapped)
          ,(assignement-conversion t wrapped) 
          ,(assignement-conversion f wrapped)))

    ((define ,name ,val)
     `(define ,name ,(assignement-conversion val wrapped)))

    ((,func . ,args)
     (map (lambda (e) (assignement-conversion e wrapped)) expr))

    (,_ expr)))

                           



