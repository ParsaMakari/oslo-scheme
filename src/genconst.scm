(include "read.scm") 

(define const-code '())
(define const-count 0)
(define const-table '())

(define (def-const obj construct)
  (set! const-count (+ const-count 1))
  (let ((var (string->symbol (string-append "_" (number->string const-count)))))
    (set! const-code (cons `(define ,var ,construct) const-code))
    (set! const-table (cons (cons obj var) const-table))
    var))

(define (gen-const obj)
  (let ((x (assq obj const-table)))
    (if x
        (cdr x)
        (cond ((pair? obj)
               (def-const
                 obj
                 `($cons ,(gen-const (car obj))
                         ,(gen-const (cdr obj)))))

              ((vector? obj)
               (def-const
                 obj
                 `(let ((vec ($make-vector ,(vector-length obj) 0)))
                    ,@(map (lambda (i)
                             `($vector-set! vec ,i ,(gen-const (vector-ref obj i))))
                           (iota (vector-length obj)))
                    vec)))

              ((string? obj)
               (def-const
                 obj
                 `(let ((str ($make-string ,(string-length obj) #\space)))
                    ,@(map (lambda (i)
                             `($string-set! str ,i ,(string-ref obj i)))
                           (iota (string-length obj)))
                    str)))

              ((symbol? obj)
               (def-const
                 obj
                 `($string->symbol ,(gen-const (symbol->string obj)))))

              ((or (null? obj) (number? obj) (boolean? obj) (char? obj))
               obj)

              (else
               `(quote ,obj))))))


;;remove constant litterals from program
(define (lift-constants expr)
  (cond ((symbol? expr) expr)                     
        ((or (vector? expr) (string? expr))       
         (gen-const expr))
        ((not (pair? expr)) expr) ; numbers, chars, booleans
        ((eq? (car expr) 'quote)
         (gen-const (cadr expr)))
        (else
         (map lift-constants expr)))) ; application

;;generate program 
(define (gen-no-const-prog expr)
  (let ((program (lift-constants expr)))
    (append (reverse const-code) (list program))))
