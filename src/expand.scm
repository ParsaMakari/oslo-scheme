(import (_match))

;; Table of macro expansion procedures.
(define macros '())

;; Returns the macro expansion procedure if it exists.
(define (lookup-macro name)
  (let ((entry (assq name macros)))
    (if entry
        (cdr entry)
        #f)))

;; Registers a macro expansion procedure.
(define (add-macro! name proc)
  (set! macros
        (cons (cons name proc) macros)))

;; Evaluates and registers a macro definition.
(define (expand-define-macro expr)
  (match expr
    ((define-macro ,name ,lambda-expr)
     (let ((proc (eval lambda-expr)))
       (if (and (symbol? name) (procedure? proc))
           (begin
             (add-macro! name proc)
             #f)
           (error "Invalid macro definition" expr))))
    (,_ (error "Ill-formed define-macro" expr))))

(define (expand expr)
  (match expr
	 ((define-macro . ,_) (expand-define-macro expr))
	 ((define ,name ,value) when (symbol? name) expr)
	 ((,name . ,args) when (and (symbol? name)
                          (lookup-macro name))
          (apply (lookup-macro name) args))
         ((let ,name . ,_)   when (symbol? name)
          (expand-named-let expr))
         ((let ,bdgs ,e1 ,e2 . ,rest)
          (expand-let-body expr))
         ((lambda ,params ,e1 ,e2 . ,rest)
          (expand-lambda-body expr))
         (,_                 expr)))

(define (expand-named-let expr)
  (let ((name (cadr expr))
        (bindings (caddr expr))
        (body (cdddr expr))
        (self (gensym)))
    `(let ((,self (lambda (,self ,@(map car bindings))
                 (let ((,name (lambda ,(map car bindings) 
                                (,self ,self ,@(map car bindings)))))
                   ,@body))))
       (,self ,self ,@(map cadr bindings)))))

;; Transforms internal definitions into letrec bindings.
(define (expand-body body)
  (let loop ((rest body)
             (bindings '()))
    (match rest
      (((define ,name ,value) . ,next)
       when (symbol? name)
       (loop next
             (cons (list name value) bindings)))

      (((define (,name . ,params) . ,def-body) . ,next)
       when (symbol? name)
       (loop next
             (cons (list name
                         `(lambda ,params ,@def-body))
                   bindings)))

      (,_
       (if (null? bindings)
           `(begin ,@rest)
           `(letrec ,(reverse bindings) ,@rest))))))

(define (expand-let-body expr)
  (match expr
    ((let ,bdgs . ,body)
     `(let ,bdgs ,(expand-body body)))))

(define (expand-lambda-body expr)
  (match expr
    ((lambda ,params . ,body)
     `(lambda ,params ,(expand-body body)))))
