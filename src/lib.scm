(define $symtab '())

;;---macro definitions---

(define-macro and
  (lambda exprs
    (if (null? exprs)
        #t
        (if (null? (cdr exprs))
            (car exprs)
            (cons 'if
                  (cons (car exprs)
                        (cons (cons 'and (cdr exprs))
                              (cons #f '()))))))))

(define-macro begin
  (lambda exprs
    (cond
      ((null? exprs) #f)
      ((null? (cdr exprs)) (car exprs))
      (else
       (let ((e (gensym)))
         (list 'let
               (list (list e (car exprs)))
               (cons 'begin (cdr exprs))))))))

(define-macro cond
  (lambda clauses
    (if (null? clauses)
        (error "Ill-formed special form (cond)")
        (let loop ((clauses clauses))
          (if (null? clauses)
              #f
              (let ((clause (car clauses))
                    (rest (cdr clauses)))
                (cond
                  ((not (pair? clause))
                   (error "Ill-formed cond clause"))

                  ((eq? (car clause) 'else)
                   (if (null? rest)
                       (cons 'begin (cdr clause))
                       (error "else clause must be last")))

                  ((null? (cdr clause))
                   (let ((t (gensym)))
                     (list 'let
                           (list (list t (car clause)))
                           (list 'if t t (loop rest)))))

                  (else
                   (list 'if
                         (car clause)
                         (cons 'begin (cdr clause))
                         (loop rest))))))))))

(define-macro or
  (lambda exprs
    (cond
      ((null? exprs) #f)
      ((null? (cdr exprs)) (car exprs))
      (else
       (let ((e (gensym)))
         (list 'let
               (list (list e (car exprs)))
               (list 'if e e
                     (cons 'or (cdr exprs)))))))))

(define-macro let*
  (lambda (bindings . body)
    (if (null? bindings)
        (cons 'let
              (cons '() body))
        (list 'let
              (list (car bindings))
              (cons 'let*
                    (cons (cdr bindings) body))))))

(define-macro delay
  (lambda (body)
    (let ((promise (gensym)))
      (list 'let
            (list (list promise (list 'make-vector 3 #f)))
            (list 'vector-set! promise 2 (list 'lambda '() body))
            promise))))

(define-macro define
  (lambda (signature . body)
    (if (pair? signature)
        (list 'define
              (car signature)
              (cons 'lambda
                    (cons (cdr signature) body)))
        (error "Ill-formed define"))))

(define-macro letrec
  (lambda (bindings . body)

    (define (lambda-expr? e)
      (and (pair? e) (eq? (car e) 'lambda)))

    (define (expand-lambda-letrec bindings body)
      (let* ((names (map car bindings))
             (lambdas (map cadr bindings))
             (selves (map (lambda (n) (gensym)) names)))

        (define (rebind)
          (map (lambda (name lam self)
                 (let ((params (cadr lam)))
                   (list name
                         (list 'lambda
                               params
                               (cons self
                                     (append selves params))))))
               names lambdas selves))

        (list 'let
              (map (lambda (self lam)
                     (let ((params (cadr lam))
                           (lam-body (cddr lam)))
                       (list self
                             (list 'lambda
                                   (append selves params)
                                   (cons 'let
                                         (cons (rebind)
                                               lam-body))))))
                   selves lambdas)
              (cons 'let
                    (cons (rebind) body)))))

    (let* ((fun-bindings
            (filter (lambda (b)
                      (lambda-expr? (cadr b)))
                    bindings))
           (val-bindings
            (filter (lambda (b)
                      (not (lambda-expr? (cadr b))))
                    bindings)))
      (list 'let
            val-bindings
            (expand-lambda-letrec fun-bindings body)))))

;; Expands list expressions into nested cons expressions.

(define-macro list
  (lambda args
    (if (null? args)
        (list 'quote '())
        (list 'cons
              (car args)
              (cons 'list (cdr args))))))

;;---primitive function wrappers---

(define (read-u8) ($read-u8))

(define (println expr) ($println expr))

(define (+ x y) ($+ x y))

(define (- x y) ($- x y))

(define (* x y) ($* x y))

(define (quotient x y) ($quotient x y)) 

(define (remainder x y) ($remainder x y))

(define (> x y) ($> x y))

(define (>= x y) ($>= x y))

(define (< x y) ($< x y)) 

(define (<= x y) ($<= x y))

(define (= x y) ($= x y))

(define (modulo expr1 expr2)
  ($modulo expr1 expr2))

(define (number? expr)
  ($number? expr))

(define (write-u8 expr)
  ($write-u8 expr))

(define (integer->char expr)
  ($integer->char expr))

(define (char->integer expr)
  ($char->integer expr))

(define (char? expr)
  ($char? expr))

(define (make-string expr1 expr2)
  ($make-string expr1 expr2)) 

(define (string-ref expr1 expr2)
  ($string-ref expr1 expr2))

(define (string-set! expr1 expr2 expr3)
  ($string-set! expr1 expr2 expr3))

(define (string-length expr)
  ($string-length expr))
 
(define (string? expr)
  ($string? expr))
 
(define (make-vector expr1 expr2)
  ($make-vector expr1 expr2))
 
(define (vector-ref expr1 expr2)
  ($vector-ref expr1 expr2))
 
(define (vector-set! expr1 expr2 expr3)
  ($vector-set! expr1 expr2 expr3))
 
(define (vector-length expr)
  ($vector-length expr))
 
(define (vector? expr)
  ($vector? expr))
 
(define (symbol->string expr)
  ($symbol->string expr))
 
(define (symbol? expr)
  ($symbol? expr))
 
(define (cons expr1 expr2)
  ($cons expr1 expr2))
 
(define (car expr)
  ($car expr))
 
(define (cdr expr)
  ($cdr expr))
 
(define (set-car! expr1 expr2)
  ($set-car! expr1 expr2))
 
(define (set-cdr! expr1 expr2)
  ($set-cdr! expr1 expr2))
 
(define (pair? expr)
  ($pair? expr))
 
(define (procedure? expr)
  ($procedure? expr))
 
(define (eq? expr1 expr2)
  ($eq? expr1 expr2))

;;--predifined procdures---

(define ($boolean? expr)
  (or ($eq? expr #f) ($eq? expr #t)))

(define (boolean? expr)
  ($boolean? expr))

(define ($null? expr)
  ($eq? expr '()))

(define (null? expr)
  ($null? expr))

(define (member element lst)
  (if ($pair? lst)
      (if ($equal? element ($car lst))
          lst
          (member element ($cdr lst)))
      #f))

(define (assoc key alist)
  (if ($null? alist)
      #f
      (if ($equal? ($car ($car alist)) key)
          ($car alist)
          (assoc key ($cdr alist)))))

(define (append list1 list2)
  (if ($null? list1)
      list2
      ($cons ($car list1) (append ($cdr list1) list2))))


(define ($reverse lst)
  (let loop ((lst lst) (acc '()))
    (if ($null? lst)
        acc
        (loop ($cdr lst) ($cons ($car lst) acc)))))

(define (reverse lst)
  ($reverse lst))


(define ($length lst)
  (if ($null? lst)
      0
      (+ 1 (length ($cdr lst)))))

(define (length lst)
  ($length lst))

(define (map fn lst)
  (if ($null? lst)
      '()
      ($cons (fn ($car lst)) (map fn ($cdr lst)))))

;;--char procdures---

(define ($char=? char1 char2)
  ($eq? char1 char2)) 

(define (char=? char1 char2)
  ($char=? char1 char2)) 

(define ($char<? char1 char2)
  ($< char1 char2))

(define (char<? char1 char2)
  ($char<? char1 char2))

(define ($char<=? char1 char2)
  ($<= char1 char2))

(define (char<=? char1 char2)
  ($char<=? char1 char2))

(define ($char>? char1 char2)
  ($> char1 char2)) 

(define (char>? char1 char2)
  ($char>? char1 char2))  

(define ($char>=? char1 char2)
  ($>= char1 char2)) 

(define (char>=? char1 char2)
  ($char>=? char1 char2)) 

;;---String procdures---

(define ($string-compare-loop str1 str2 i len1 len2)
  (if ($eq? i len1)
      (if ($eq? i len2) 0 -1)
      (if ($eq? i len2)
          1
          (if ($char=? ($string-ref str1 i) ($string-ref str2 i))
              ($string-compare-loop str1 str2 ($+ i 1) len1 len2)
              (if ($char<? ($string-ref str1 i) ($string-ref str2 i))
                  -1
                  1)))))

(define ($string-compare str1 str2)
  ($string-compare-loop str1 str2 0 ($string-length str1) ($string-length str2)))

(define ($string=? str1 str2)
  ($eq? ($string-compare str1 str2) 0))

(define (string=? str1 str2)
  ($string=? str1 str2))

(define (string<? str1 str2)
  ($eq? ($string-compare str1 str2) -1))

(define (string<=? str1 str2)
  (if ($eq? ($string-compare str1 str2) 1) #f #t))

(define (string>? str1 str2)
  ($eq? ($string-compare str1 str2) 1))

(define (string>=? str1 str2)
  (if ($eq? ($string-compare str1 str2) -1) #f #t))

(define ($sym-lookup lst str)
  (cond
    (($not ($pair? lst))
     (let ((sym ($_make-symbol str)))
       (set! $symtab ($cons sym $symtab))
       sym))
    (($_string-sym=? ($car lst) str)
     ($car lst))
    (else
     ($sym-lookup ($cdr lst) str))))

(define ($string->symbol str)
  ($sym-lookup $symtab str))

(define (string->symbol str)
  ($string->symbol str))

(define ($char->digit c)
  (let ((d (- ($char->integer c) ($char->integer #\0))))
    (if (and ($>= d 0) ($<= d 9)) d #f)))

(define ($string->number str)
  (let ((len ($string-length str)))
    (if ($= len 0)
        #f
        (let* ((c ($string-ref str 0))
               (neg? ($char=? c #\-))
               (start (if (or neg? ($char=? c #\+)) 1 0)))
          (if (= start len)
              #f
              (let loop ((i start) (acc 0))
                (if (= i len)
                    acc
                    (let ((d ($char->digit ($string-ref str i))))
                      (if d
                          (loop (+ i 1)
                                (if neg?
                                    (- (* acc 10) d)
                                    (+ (* acc 10) d)))
                          #f)))))))))

(define (string->number str)
  ($string->number str))

(define ($digit->char digit)
  ($integer->char ($+ digit ($char->integer #\0))))

(define ($number-digit-length num)
  (let ((quot ($quotient num 10)))
    (if ($= quot 0)
        1
        ($+ ($number-digit-length quot) 1))))

(define ($not expr)
  (if ($eq? expr #f)
      #t
      #f))

(define (not expr)
  ($not expr))

(define ($number->string num)
  (let* ((neg? ($< num 0))
         (len (if neg?
                  (+ ($number-digit-length num) 1)
                  ($number-digit-length num)))
         (str ($make-string len #\0)))
    (let loop ((n num) (i (- len 1)))
      (let ((r ($remainder n 10)))
        ($string-set! str i ($digit->char (if neg? (- 0 r) r))))
      (if ($not ($= ($quotient n 10) 0))
          (loop ($quotient n 10) (- i 1))
          #f))
    (if neg?
        ($string-set! str 0 #\-)
        #f)
    str))

(define (number->string num)
  ($number->string num))

(define ($eqv? expr1 expr2)
  (if ($number? expr1)
      (and ($number? expr2)
           ($= expr1 expr2))
      ($eq? expr1 expr2)))

(define (eqv? expr1 expr2)
  ($eqv? expr1 expr2))


(define ($vector-equal? v1 v2)
  (let ((len ($vector-length v1)))
    (and ($= len ($vector-length v2))
         (let loop ((i 0))
           (if ($= i len)
               #t
               (and ($equal? ($vector-ref v1 i) ($vector-ref v2 i))
                    (loop ($+ i 1))))))))

(define ($equal? expr1 expr2)
  (cond
    (($pair? expr1)
     (and ($pair? expr2)
          ($equal? ($car expr1) ($car expr2))
          ($equal? ($cdr expr1) ($cdr expr2))))
    (($string? expr1)
     (and ($string? expr2) ($string=? expr1 expr2)))
    (($vector? expr1)
     (and ($vector? expr2) ($vector-equal? expr1 expr2)))
    (else
     ($eqv? expr1 expr2))))

(define (equal? expr1 expr2)
  ($equal? expr1 expr2))

(define $buf #f) ;input buffer,#f means buffer is empty

(define ($read-char)
  (let ((c (peek-char)))
    (set! $buf #f)
    c))

(define (read-char)
  ($read-char))

(define ($peek-char)
  (or $buf
      (let ((x ($read-u8)))
        (set! $buf (and (>= x 0) (integer->char x)))
        $buf)))

(define (peek-char)
  ($peek-char))

(define ($write-char expr)
  ($write-u8 ($char->integer expr)))

(define (write-char expr)
  ($write-char expr))

(define ($write-digits num)
  (let ((q ($quotient num 10))
        (r ($remainder num 10)))
    (if ($not($= q 0))
        ($write-digits q)
        #f)
    ($write-char ($digit->char ($- 0 r)))))

(define ($write-number num)
  (if ($< num 0)
      (begin
        ($write-char #\-)
        ($write-digits num)
        )
      ($write-digits ($- 0 num))))

(define (newline)
  (write-char #\newline))

(define (write expr)
  (cond
    (($number? expr)    ($write-number expr))

    (($char? expr)      (begin
                          ($write-char #\#)
                          ($write-char #\\)
                          ($write-char expr)))

    (($boolean? expr)   (if ($eq? expr #f)
                            (begin
                              ($write-char #\#)
                              ($write-char #\f))
                            (begin
                              ($write-char #\#)
                              ($write-char #\t))))

    (($string? expr)
     (begin
       ($write-char #\")
       (let ((len ($string-length expr)))
         (let loop ((index 0))
           (if ($< index len)
               (let ((c ($string-ref expr index)))
                 (cond (($char=? c #\")       ($write-char #\\) ($write-char #\"))
                       (($char=? c #\\)       ($write-char #\\) ($write-char #\\))
                       (($char=? c #\newline) ($write-char #\\) ($write-char #\n))
                       (else                  ($write-char c)))
                 (loop ($+ index 1)))
               #f)))

   ($write-char #\")))
    (($pair? expr) (begin
                     ($write-char #\()
                     (write ($car expr))
                     (let loop ((rest ($cdr expr)))
                       (cond (($pair? rest)
                              ($write-char #\space)
                              (write ($car rest))
                              (loop ($cdr rest)))
                             (($null? rest) #f) ;dummy value
                             (else
                               ($write-char #\space)
                               ($write-char #\.)
                               ($write-char #\space)
                               (write rest))))
                     ($write-char #\))))

    (($null? expr) (begin
                     ($write-char #\()
                     ($write-char #\))))

    (($symbol? expr) (display ($symbol->string expr)))

    (($vector? expr) (begin
                       ($write-char #\#)
                       ($write-char #\()
                       (let ((len ($vector-length expr)))
                         (if ($> len 0)
                             (begin
                               (write ($vector-ref expr 0))
                               (let loop ((index 1))
                                 (if ($< index len)
                                     (begin
                                       ($write-char #\space)
                                       (write ($vector-ref expr index))
                                       (loop ($+ index 1)))
                                     ($write-char #\)))))
                             ($write-char #\))))))))



(define (display expr)
  (cond
    (($number? expr)    ($write-number expr))

    (($char? expr)      ($write-char expr))

    (($boolean? expr)   (if ($eq? expr #f)
                            (begin
                              ($write-char #\#)
                              ($write-char #\f))
                            (begin
                              ($write-char #\#)
                              ($write-char #\t))))

    (($string? expr) (let ((len ($string-length expr)))
                       (let loop ((index 0 ))
                         (if ($< index len)
                             (begin
                               ($write-char ($string-ref expr index))
                               (loop ($+ index 1)))
                             #f))))
    (($pair? expr) (begin
                     ($write-char #\()
                     (display ($car expr))
                     (let loop ((rest ($cdr expr)))
                       (cond (($pair? rest)
                              ($write-char #\space)
                              (display ($car rest))
                              (loop ($cdr rest)))
                             (($null? rest) #f) 
                             (else
                               ($write-char #\space)
                               ($write-char #\.)
                               ($write-char #\space)
                               (display rest))))
                     ($write-char #\))))

    (($null? expr) (begin
                     ($write-char #\()
                     ($write-char #\))))

    (($symbol? expr) (display ($symbol->string expr)))

    (($vector? expr) (begin
                       ($write-char #\#)
                       ($write-char #\()
                       (let ((len ($vector-length expr)))
                         (if ($> len 0)
                             (begin
                               (display ($vector-ref expr 0))
                               (let loop ((index 1))
                                 (if ($< index len)
                                     (begin
                                       ($write-char #\space)
                                       (display ($vector-ref expr index))
                                       (loop ($+ index 1)))
                                     ($write-char #\)))))
                             ($write-char #\))))))))

(define (force promise)
  (if (vector-ref promise 0) ;;promise already  forced
      (vector-ref promise 1)
      (let ((result ((vector-ref promise 2))))
        (vector-set! promise 0 #t)
        (vector-set! promise 1 result)
        result)))



(define (read)
  (let ((c ($peek-char-non-whitespace)))
    (cond (($eof-object? c)
           c)
          (($char=? c #\.)
           ($read-char) ;skip "."
           ($read-symbol-starting-with-dot))
          (($char=? c #\()
           ($read-char) ;; skip "("
           ($read-list))
          (($char=? c #\#)
           ($read-char) ;;skip "#"
           (let ((next ($peek-char)))
             (cond
               (($eqv? next #\\)
                (begin
                  ($read-char) ;; skip "\"
                  ($read-character)))
               (($eqv? next #\()
                ($read-char) ;;skip "("
                ($read-vector))
               (else
                 ($read-bool)))))
          (($char=? c #\")
           ($read-char) ;;skip "\""
           ($read-string))
          (($char=? c #\')
           ($read-char) ;; skip "'"
           (let ((d (read)))
             (if ($vector? d)
                 d
                 ($cons 'quote ($cons d '())))))
          (else
           ($read-char) ;; skip first char
           (let ((s ($list->string ($cons c ($read-symbol)))))
             (or ($string->number s)
                 ($string->symbol s)))))))



;;list
(define ($read-list) ($read-list-tail))

(define ($read-list-tail)
  (let ((c ($peek-char-non-whitespace)))
    (cond (($char=? c #\))
           ($read-char)
           '())
          (($char=? c #\.)
           ($read-char)
           (if ($delimiter? ($peek-char))
               ($read-improper-list-tail)
               (let ((sym ($read-symbol-starting-with-dot)))
                 ($cons sym ($read-list-tail)))))
          (else
           (let ((x (read)))   
             ($cons x ($read-list-tail)))))))

(define ($read-improper-list-tail)
  (let ((last (read)))
    ($peek-char-non-whitespace)
    ($read-char)
    last))

;;bool/number/char/string/vector
(define ($read-character)
  (let ((c ($read-char)))
    (if (and ($char-alphabetic? c)
             (let ((n ($peek-char)))
               (and ($char? n) ($char-alphabetic? n))))
        (let loop ((chars ($cons c '())))
          (let ((n ($peek-char)))
            (if (and ($char? n) ($char-alphabetic? n))
                (begin ($read-char) (loop (cons n chars)))
                (let ((name ($list->string (reverse chars))))
                  (cond (($string=? name "newline") #\newline)
                        (($string=? name "space")   #\space)
                        (($string=? name "tab")     #\tab)
                        (($string=? name "return")  #\return)
                        (else                      #\nul))))))
        c)))

(define ($read-vector)
  (let loop ((items '()))
    (let ((c ($peek-char-non-whitespace)))
      (if ($char=? c #\))
          (begin
            ($read-char)
            ($list->vector ($reverse items)))
          (loop ($cons (read) items))))))

(define ($read-bool)
  (let ((c ($read-char)))
    (cond
      (($char=? c #\f)
       #f)
      (else
       #t))))

(define ($read-symbol)
  (let ((c ($peek-char)))
    (if ($delimiter? c)
        '()
        (begin
          ($read-char)
          ($cons c ($read-symbol))))))

(define ($read-string)
  (let loop ((chars '()))
    (let ((c ($read-char)))
      (cond (($char=? c #\")
             ($list->string ($reverse chars)))
            (($char=? c #\\)
             (let ((e ($read-char)))
               (loop ($cons (if ($char=? e #\n) #\newline e) chars))))
            (else
             (loop ($cons c chars)))))))

;;read utilities

(define ($eof-object? c) ($eq? c #f))

(define ($char-alphabetic? c)
  (let ((n ($char->integer c)))
    (or (and ($<= 65 n) ($<= n 90))     
        (and ($<= 97 n) ($<= n 122)))))  

(define ($delimiter? c)
  (or ($eof-object? c)
      ($whitespace? c)
      ($char=? c #\() ($char=? c #\))
      ($char=? c #\") ($char=? c #\;)))

(define ($peek-char-non-whitespace)
  (let ((c ($peek-char)))
    (cond (($eof-object? c) c)
          (($whitespace? c)
           ($read-char)
           ($peek-char-non-whitespace))
          (($char=? c #\;)
           ($read-char)
           ($skip-comment)
           ($peek-char-non-whitespace))
          (else c))))

(define ($whitespace? c)
  ($<= ($char->integer c) 32))

(define ($read-symbol-starting-with-dot)
    (let ((s ($list->string ($cons #\. ($read-symbol)))))
        ($string->symbol s)))

(define ($skip-comment)
  (let loop ((c ($read-char)))
    (if (or ($eof-object? c)
            ($char=? c #\newline))
        #f
        (loop ($read-char)))))

(define ($list->string lst)
  (let* ((len ($length lst))
         (str ($make-string len #\a)))
    (let loop ((lst lst) (i 0))
      (if ($null? lst)
          str
          (begin
            ($string-set! str i ($car lst))
            (loop ($cdr lst) ($+ i 1)))))))

(define ($list->vector lst)
  (let* ((len ($length lst))
         (vec ($make-vector len 0)))
    (let loop ((lst lst) (i 0))
      (if ($null? lst)
          vec
          (begin
            ($vector-set! vec i ($car lst))
            (loop ($cdr lst) ($+ i 1)))))))



;;The following is the implementation of the eval function by Marc Feeley
(define $assq
  (lambda (key alst)
    (if ($pair? alst)
        (let ((x ($car alst)))
          (if ($eq? key ($car x))
              x
              ($assq key ($cdr alst))))
        #f)))

(define $memq
  (lambda (x lst)
    (if ($pair? lst)
        (if ($eq? x ($car lst))
            lst
            ($memq x ($cdr lst)))
        #f)))

(define $append
  (lambda (lst1 lst2)
    (if ($pair? lst1)
        ($cons ($car lst1)
               ($append ($cdr lst1) lst2))
        lst2)))


(define $map
  (lambda (f lst)
    (if ($pair? lst)
        ($cons ($apply f ($cons ($car lst) '()))
               ($map f ($cdr lst)))
        '())))


(define $apply
  (lambda (proc args)
    (if ($procedure? proc)

        (if ($pair? args)
            (let ((arg1 ($car args))
                  (args ($cdr args)))
              (if ($pair? args)
                  (let ((arg2 ($car args))
                        (args ($cdr args)))
                    (if ($pair? args)
                        (let ((arg3 ($car args))
                              (args ($cdr args)))
                          (if ($pair? args)
                              (let ((arg4 ($car args))
                                    (args ($cdr args)))
                                (if ($pair? args)
                                    (let ((arg5 ($car args))
                                          (args ($cdr args)))
                                      (if ($pair? args)
                                          (let ((arg6 ($car args))
                                                (args ($cdr args)))
                                            (if ($pair? args)
                                                (begin
                                                  ($println "RUN TIME ERROR -- number of arguments exceeds implementation limit")
                                                  ($halt))
                                                (proc arg1 arg2 arg3 arg4 arg5 arg6)))
                                          (proc arg1 arg2 arg3 arg4 arg5)))
                                    (proc arg1 arg2 arg3 arg4)))
                              (proc arg1 arg2 arg3)))
                        (proc arg1 arg2)))
                  (proc arg1)))
            (proc))

        (if ($eval-closure? proc)
            (let ((state ($eval-closure-state proc)))
              (let ((n-code ($car state))
                    (rte ($cdr state)))
                (let ((n ($car n-code))
                      (code ($cdr n-code)))
                  ($eval-enter-closure args n rte code))))
            (begin
              ($println "RUN TIME ERROR -- call of a non-procedure")
              ($halt))))))

(define $gensym-count 0)

(define $gensym
  (lambda ()
    (begin
      (set! $gensym-count ($+ $gensym-count 1))
      ($string->symbol
       ($string-append "_g" ($number->string $gensym-count))))))

(define $string-append
  (lambda (str1 str2)
    (let ((len1 ($string-length str1))
          (len2 ($string-length str2)))
      (let ((result ($make-string ($+ len1 len2) #\_)))
        (begin
          ($string-move! str1 0 result 0)
          ($string-move! str2 0 result len1))))))

(define $string-move!
  (lambda (str i dest j)
    (if ($< i ($string-length str))
        (begin
          ($string-set! dest j ($string-ref str i))
          ($string-move! str ($+ i 1) dest ($+ j 1)))
        dest)))

(define $halt
  (lambda ()
    ($halt)))

(define $match-failed
  (lambda (x)
    (begin
      ($println "MATCH FAILED")
      ($halt))))

(define $eval-syntax-error
  (lambda (expr)
    (begin
      ($println "SYNTAX ERROR")
      ($halt))))

(define $eval-wrong-nargs
  (lambda ()
    (begin
      ($println "RUN TIME ERROR -- wrong number of arguments")
      ($halt))))

(define $eval-closure-marker
  ($cons 'closure '()))

(define $eval-procedure?
  (lambda (x)
    (or ($procedure? x)
        ($eval-closure? x))))

(define $eval-closure?
  (lambda (x)
    (and ($pair? x)
         ($eq? ($car x) $eval-closure-marker))))

(define $eval-make-closure
  (lambda (state)
    ($cons $eval-closure-marker state)))

(define $eval-closure-state
  (lambda (clo)
    ($cdr clo)))

(define $eval-non-closure-pair?
  (lambda (x)
    (and ($pair? x)
         ($eq? #f ($eq? ($car x) $eval-closure-marker)))))

(define $expand-and
  (lambda (expr)
    (let ((args ($cdr expr)))
      (if ($pair? args)
          (let ((rest ($cdr args)))
            (if ($pair? rest)
                ($cons 'if
                       ($cons ($car args)
                              ($cons ($cons 'and rest)
                                     ($cons #f
                                            '()))))
                ($car args)))
          #t))))

(define $expand-or
  (lambda (expr)
    (let ((args ($cdr expr)))
      (if ($pair? args)
          (let ((rest ($cdr args)))
            (if ($pair? rest)
                (let ((tmp ($gensym)))
                  ($cons 'let
                         ($cons ($cons ($cons tmp
                                              ($cons ($car args)
                                                     '()))
                                       '())
                                ($cons ($cons 'if
                                              ($cons tmp
                                                     ($cons tmp
                                                            ($cons ($cons 'or rest)
                                                                   '()))))
                                       '()))))
                ($car args)))
          #f))))

(define $expand-let
  (lambda (expr)
    (let ((args ($cdr expr)))
      (if (and ($pair? args)
               ($pair? ($cdr args)))
          ($cons ($cons 'lambda
                        ($cons ($map $binding-var
                                     ($car args))
                               ($cdr args)))
                 ($map $binding-expr
                       ($car args)))
          ($eval-syntax-error expr)))))

(define $expand-let*
  (lambda (expr)
    (let ((args ($cdr expr)))
      (if (and ($pair? args)
               ($pair? ($cdr args)))
          ($cons 'let
                 (if (and ($pair? ($car args))
                          ($pair? ($cdr ($car args))))
                     ($cons ($cons ($car ($car args)) '())
                            ($cons ($cons 'let*
                                          ($cons ($cdr ($car args))
                                                 ($cdr args)))
                                   '()))
                     args))
          ($eval-syntax-error expr)))))

(define $expand-match-if-equal?
  (lambda (expr var pattern yes no)
    (if (and ($pair? pattern)
             ($eq? ($car pattern) 'unquote)
             ($pair? ($cdr pattern))
             ($null? ($cdr ($cdr pattern))))
        ($cons 'let
               ($cons ($cons ($cons ($car ($cdr pattern))
                                    ($cons var
                                           '()))
                             '())
                      ($cons yes
                             '())))
        (if (or ($null? pattern)
                ($symbol? pattern)
                ($boolean? pattern)
                ($number? pattern)
                ($char? pattern)
                ($string? pattern))
            ($cons 'if
                   ($cons ($cons '$equal?
                                 ($cons var
                                        ($cons ($cons 'quote
                                                      ($cons pattern
                                                             '()))
                                               '())))
                          ($cons yes
                                 ($cons no
                                        '()))))
            (if ($pair? pattern)
                (let ((carvar ($gensym))
                      (cdrvar ($gensym)))
                  ($cons
                   'if
                   ($cons
                    ($cons '$pair?
                           ($cons var
                                  '()))
                    ($cons
                     ($cons
                      'let
                      ($cons
                       ($cons
                        ($cons carvar
                               ($cons ($cons '$car
                                             ($cons var
                                                    '()))
                                      '()))
                        '())
                       ($cons
                        ($expand-match-if-equal?
                         expr
                         carvar
                         ($car pattern)
                         ($cons 'let
                                ($cons ($cons ($cons cdrvar
                                                     ($cons ($cons '$cdr
                                                                   ($cons var
                                                                          '()))
                                                            '()))
                                              '())
                                       ($cons ($expand-match-if-equal?
                                               expr
                                               cdrvar
                                               ($cdr pattern)
                                               yes
                                               no)
                                              '())))
                         no)
                        '())))
                     ($cons no
                            '())))))
                ($eval-syntax-error expr))))))

(define $expand-match-clauses
  (lambda (expr var fns1 fns2 clauses body)
    (if ($pair? clauses)
        (let ((clause ($car clauses)))
          ($expand-match-clauses
           expr
           var
           ($cdr fns1)
           ($cdr fns2)
           ($cdr clauses)
           ($cons
            'let
            ($cons
             ($cons
              ($cons
               ($car fns1)
               ($cons
                ($cons
                 'lambda
                 ($cons
                  ($cons
                   var
                   '())
                  ($cons
                   ($expand-match-if-equal?
                    expr
                    var
                    ($car clause)
                    (if (and ($eq? ($car ($cdr clause)) 'when)
                             ($pair? ($cdr ($cdr clause))))
                        ($cons 'if
                               ($cons ($car ($cdr ($cdr clause)))
                                      ($cons ($car ($cdr ($cdr ($cdr clause))))
                                             ($cons ($cons ($car fns2)
                                                           ($cons var
                                                                  '()))
                                                    '()))))
                        ($car ($cdr clause)))
                    ($cons ($car fns2)
                           ($cons var
                                  '())))
                   '())))
                '()))
              '())
             ($cons body
                    '())))))
        body)))

(define $expand-match
  (lambda (expr)
    (let ((subject
           ($car ($cdr expr)))
          (clauses
           ($cdr ($cdr expr)))
          (var
           ($gensym))
          (err
           ($gensym)))
      (let ((fns
             ($append ($map (lambda (x) ($gensym))
                            clauses)
                      ($cons err
                             '()))))
        ($cons
         'let
         ($cons
          ($cons ($cons var
                        ($cons subject
                               '()))
                 '())
          ($cons
           ($cons
            'let
            ($cons
             ($cons
              ($cons err
                     ($cons ($cons 'lambda
                                   ($cons ($cons var
                                                 '())
                                          ($cons ($cons '$match-failed
                                                        ($cons var
                                                               '()))
                                                 '())))
                            '()))
              '())
             ($cons ($expand-match-clauses
                     expr
                     var
                     fns
                     ($cdr fns)
                     clauses
                     ($cons ($car fns)
                            ($cons var
                                   '())))
                    '())))
           '())))))))

(define $expand-define
  (lambda (expr)
    ($eval-syntax-error expr)))

(define $expand-define-macro
  (lambda (expr)
    ($eval-syntax-error expr)))

(define $binding-var
  (lambda (x)
    (if ($pair? x)
        ($car x)
        ($eval-syntax-error x))))

(define $binding-expr
  (lambda (x)
    (if (and ($pair? x)
             ($pair? ($cdr x)))
        ($car ($cdr x))
        ($eval-syntax-error x))))

(define $eval
  (lambda (expr)
    ($eval-run ($eval-comp-top expr) ($eval-grte))))

(define $eval-run
  (lambda (code rte)
    (($car code) ($cdr code) rte)))

(define $eval-global-cte
  ($cons 0 ;; number of non-global variables in scope
         '()))

(define $eval-define-global-macro
  (lambda (name expander)
    ($set-cdr! $eval-global-cte
      ($cons ($cons name expander) ($cdr $eval-global-cte)))))

(define $eval-gcte
  (lambda ()
    $eval-global-cte))

(define $cte-fs
  (lambda (cte)
    ($car cte)))

(define $cte-lookup
  (lambda (cte name)
    ($assq name ($cdr cte))))

(define $eval-global-rte
  '())

(define $eval-define-global-var
  (lambda (name val)
    (set! $eval-global-rte
      ($cons ($cons name val) $eval-global-rte))))

(define $eval-grte
  (lambda ()
    $eval-global-rte))

(define $rte-loc-ref
  (lambda (rte i)
    (if ($= i 0)
        ($car rte)
        ($rte-loc-ref ($cdr rte) ($- i 1)))))

(define $rte-loc-set!
  (lambda (rte i val)
    (if ($= i 0)
        ($set-car! rte val)
        ($rte-loc-set! ($cdr rte) ($- i 1) val))))

(define $rte-glo-ref
  (lambda (rte name)
    (let ((x ($car rte)))
      (if ($eq? ($car x) name)
          ($cdr x)
          (let ((rest ($cdr rte)))
            (if ($pair? rest)
                ($rte-glo-ref rest name)
                (begin
                  ($println "RUN TIME ERROR -- unbound global variable:")
                  ($println ($symbol->string name))
                  ($halt))))))))

(define $rte-glo-set!
  (lambda (rte name val)
    (let ((x ($car rte)))
      (if ($eq? ($car x) name)
          ($set-cdr! x val)
          (let ((rest ($cdr rte)))
            (if ($pair? rest)
                ($rte-glo-set! rest name val)
                ($set-cdr! rte ($cons ($cons name val) '()))))))))

(define $eval-comp-top
  (lambda (expr)
    (if ($pair? expr)
        (let ((form ($car expr))
              (rest ($cdr expr)))
          (if ($eq? form 'begin)
              ($eval-comp-top-begin rest)
              (if (or ($eq? form 'define)
                      ($eq? form 'define-macro))
                  ($eval-comp-top-define expr)
                  ($eval-comp expr ($eval-gcte)))))
        ($eval-comp expr ($eval-gcte)))))

(define $eval-comp-top-begin
  (lambda (rest)
    (if ($pair? rest)
        (if ($pair? ($cdr rest))
            (let ((code ($eval-comp-top ($car rest))))
              ($eval-gen-seq code ($eval-comp-top-begin ($cdr rest))))
            ($eval-comp-top ($car rest)))
        ($eval-gen-lit #f))))

(define $eval-comp-top-define
  (lambda (expr)
    (let ((rest ($cdr expr)))
      (if (and ($pair? rest)
               ($pair? ($cdr rest)))
          (let ((pattern ($car rest)))
            (if (and ($pair? pattern)
                     ($symbol? ($car pattern)))
                ($eval-comp-top-define-aux expr
                                           ($car pattern)
                                           ($cons 'lambda
                                                  ($cons ($cdr pattern)
                                                         ($cdr rest))))
                (if ($null? ($cdr ($cdr rest)))
                    ($eval-comp-top-define-aux expr
                                               pattern
                                               ($car ($cdr rest)))
                    ($eval-syntax-error expr))))
          ($eval-syntax-error expr)))))

(define $eval-comp-top-define-aux
  (lambda (expr name expr2)
    (if ($symbol? name)
        (if ($eq? ($car expr) 'define)
            ($eval-gen-glo-set! name ($eval-comp expr2 ($eval-gcte)))
            (begin
              ($eval-define-global-macro
               name
               ($eval
                ($cons 'lambda
                       ($cons ($cons 'expr '())
                              ($cons ($cons 'apply
                                            ($cons expr2
                                                   ($cons ($cons 'cdr
                                                                 ($cons 'expr
                                                                        '()))
                                                          '())))
                                     '())))))
              ($eval-gen-lit #f)))
        ($eval-syntax-error expr))))

(define $eval-comp
  (lambda (expr cte)
    (if ($eval-to-self? expr)
        ($eval-gen-lit expr)
        (if ($symbol? expr)
            ($eval-comp-ref expr cte)
            (if ($pair? expr)
                (let ((form ($car expr)))
                  (let ((x ($cte-lookup cte form)))
                    (if (and x
                             ($eval-procedure? ($cdr x)))
                        ($eval-comp ($apply ($cdr x) ($cons expr '())) cte)
                        (if ($eq? form 'begin)
                            ($eval-comp-begin ($cdr expr) cte)
                            (if ($eq? form 'lambda)
                                ($eval-comp-lambda expr cte)
                                (if ($eq? form 'if)
                                    ($eval-comp-if expr cte)
                                    (if ($eq? form 'set!)
                                        ($eval-comp-set! expr cte)
                                        (if ($eq? form 'quote)
                                            ($eval-comp-quote expr cte)
                                            ($eval-comp-call expr cte)))))))))
                ($eval-syntax-error expr))))))

(define $eval-to-self?
  (lambda (x)
    (or ($number? x)
        ($boolean? x)
        ($char? x)
        ($vector? x)
        ($string? x))))

(define $eval-comp-quote
  (lambda (expr cte)
    (if (and ($pair? expr)
             ($pair? ($cdr expr))
             ($null? ($cdr ($cdr expr))))
        ($eval-gen-lit ($car ($cdr expr)))
        ($eval-syntax-error expr))))

(define $eval-comp-ref
  (lambda (expr cte)
    (let ((x ($cte-lookup cte expr)))
      (if x
          (if ($number? ($cdr x))
              ($eval-gen-loc-ref ($- ($- ($cte-fs cte) ($cdr x)) 1))
              ($eval-syntax-error expr))
          ($eval-gen-glo-ref expr)))))

(define $eval-comp-set!
  (lambda (expr cte)
    (let ((rest ($cdr expr)))
      (if (and ($pair? rest)
               ($pair? ($cdr rest))
               ($null? ($cdr ($cdr rest))))
          (let ((var ($car rest)))
            (if ($symbol? var)
                (let ((x ($cte-lookup cte var))
                      (code ($eval-comp ($car ($cdr rest)) cte)))
                  (if x
                      (if ($number? ($cdr x))
                          ($eval-gen-loc-set! ($- ($- ($cte-fs cte) ($cdr x)) 1) code)
                          ($eval-syntax-error expr))
                      ($eval-gen-glo-set! var code)))
                ($eval-syntax-error expr)))
          ($eval-syntax-error expr)))))

(define $eval-comp-if
  (lambda (expr cte)
    (let ((rest ($cdr expr)))
      (if (and ($pair? rest)
               ($pair? ($cdr rest))
               ($pair? ($cdr ($cdr rest)))
               ($null? ($cdr ($cdr ($cdr rest)))))
          (let ((code1 ($eval-comp ($car rest) cte)))
            (let ((code2 ($eval-comp ($car ($cdr rest)) cte)))
              (let ((code3 ($eval-comp ($car ($cdr ($cdr rest))) cte)))
                ($eval-gen-if code1 code2 code3))))
          ($eval-syntax-error expr)))))

(define $eval-comp-begin
  (lambda (rest cte)
    (if ($pair? rest)
        (if ($pair? ($cdr rest))
            (let ((code ($eval-comp ($car rest) cte)))
              ($eval-gen-seq code ($eval-comp-begin ($cdr rest) cte)))
            ($eval-comp ($car rest) cte))
        ($eval-gen-lit #f))))

(define $eval-comp-lambda
  (lambda (expr cte)
    (let ((rest ($cdr expr)))
      (if (and ($pair? rest)
               ($pair? ($cdr rest)))
          (let ((params ($car rest)))
            (let ((n ($eval-param-list-length expr params '())))
              (let ((cte2 ($cte-extend-with-param-list cte params)))
                (let ((code ($eval-comp-begin ($cdr rest) cte2)))
                  ($eval-gen-closure n code)))))
          ($eval-syntax-error expr)))))

(define $eval-comp-call
  (lambda (expr cte)
    (let ((codes ($eval-comp-call-aux expr cte)))
      ($eval-gen-call codes))))

(define $eval-comp-call-aux
  (lambda (exprs cte)
    (if ($pair? exprs)
        ($cons ($eval-comp ($car exprs) cte)
               ($eval-comp-call-aux ($cdr exprs) cte))
        '())))

(define $eval-param-list-length
  (lambda (expr params seen)
    (if ($null? params)
        0
        (if ($pair? params)
            (let ((param ($car params)))
              (if ($symbol? param)
                  (if ($memq param seen)
                      ($eval-syntax-error expr)
                      (let ((n ($eval-param-list-length expr
                                                        ($cdr params)
                                                        ($cons param seen))))
                        (if ($< n 0)
                            ($- n 1)
                            ($+ n 1))))
                  ($eval-syntax-error expr)))
            (if (and ($symbol? params)
                     ($eq? #f ($memq params seen)))
                -1
                ($eval-syntax-error expr))))))

(define $cte-extend-with-param-list
  (lambda (cte params)
    (if ($null? params)
        cte
        (if ($pair? params)
            (let ((cte2 ($cte-extend-with-param-list cte ($cdr params))))
              (let ((param ($car params))
                    (fs ($car cte2)))
                ($cons ($+ fs 1) ($cons ($cons param fs) ($cdr cte2)))))
            (let ((fs ($car cte)))
              ($cons ($+ fs 1) ($cons ($cons params fs) ($cdr cte))))))))

(define $eval-gen-lit
  (lambda (val)
    ($cons (lambda (val rte)
             val)
           val)))

(define $eval-gen-loc-ref
  (lambda (i)
    ($cons (lambda (i rte)
             ($rte-loc-ref rte i))
           i)))

(define $eval-gen-loc-set!
  (lambda (i code)
    ($cons (lambda (i-code rte)
             ($rte-loc-set! rte
                            ($car i-code)
                            ($eval-run ($cdr i-code) rte)))
           ($cons i code))))

(define $eval-gen-glo-ref
  (lambda (name)
    ($cons (lambda (name rte)
             ($rte-glo-ref ($eval-grte) name))
           name)))

(define $eval-gen-glo-set!
  (lambda (name code)
    ($cons (lambda (name-code rte)
             ($rte-glo-set! ($eval-grte)
                            ($car name-code)
                            ($eval-run ($cdr name-code) rte)))
           ($cons name code))))

(define $eval-gen-if
  (lambda (code1 code2 code3)
    ($cons (lambda (codes rte)
             (if ($eval-run ($car codes) rte)
                 ($eval-run ($car ($cdr codes)) rte)
                 ($eval-run ($cdr ($cdr codes)) rte)))
           ($cons code1 ($cons code2 code3)))))

(define $eval-gen-seq
  (lambda (code1 code2)
    ($cons (lambda (codes rte)
             (begin
               ($eval-run ($car codes) rte)
               ($eval-run ($cdr codes) rte)))
           ($cons code1 code2))))

(define $eval-gen-closure
  (lambda (n code)
    ($cons (lambda (n-code rte)
             ($eval-make-closure ($cons n-code rte)))
           ($cons n code))))

(define $eval-enter-closure
  (lambda (args n rte code)
    (if ($= n -1)
        ($eval-run code ($cons args rte))
        (if ($= n 0)
            (if ($null? args)
                ($eval-run code rte)
                ($eval-wrong-nargs))
            (begin
              ($eval-enter-closure-aux args n rte)
              ($eval-run code args))))))

(define $eval-enter-closure-aux
  (lambda (args n rte)
    ;; n>=1 or n<=-2
    (if ($pair? args)
        (if ($< n 0)
            (if ($= n -2)
                ($set-cdr! args ($cons ($cdr args) rte))
                ($eval-enter-closure-aux ($cdr args) ($+ n 1) rte))
            (if ($= n 1)
                (if ($null? ($cdr args))
                    ($set-cdr! args rte)
                    ($eval-wrong-nargs))
                ($eval-enter-closure-aux ($cdr args) ($- n 1) rte)))
        ($eval-wrong-nargs))))

(define $eval-gen-call
  (lambda (codes)
    ($cons (lambda (codes rte)
             (let ((x ($eval-run* codes rte)))
               ($apply ($car x) ($cdr x))))
           codes)))

(define $eval-run*
  (lambda (codes rte)
    (if ($pair? codes)
        ($cons ($eval-run ($car codes) rte)
               ($eval-run* ($cdr codes) rte))
        '())))

;;The following is the implementation of display/write/pp by Marc Feeley
(define $vector->list
  (lambda (vect)
    ($vector->list-aux vect 0)))

(define $vector->list-aux
  (lambda (vect i)
    (if ($< i ($vector-length vect))
        ($cons ($vector-ref vect i)
               ($vector->list-aux vect ($+ i 1)))
        '())))

(define $substring
  (lambda (str start end)
    (let ((len ($- end start)))
      (let ((result ($make-string len #\_)))
        ($string-move! str start end result 0)))))

(define $string-append
  (lambda (str1 str2)
    (let ((len1 ($string-length str1))
          (len2 ($string-length str2)))
      (let ((result ($make-string ($+ len1 len2) #\_)))
        (begin
          ($string-move! str1 0 ($string-length str1) result 0)
          ($string-move! str2 0 ($string-length str2) result len1))))))

(define $string-move!
  (lambda (str i j dest k)
    (if ($< i j)
        (begin
          ($string-set! dest k ($string-ref str i))
          ($string-move! str ($+ i 1) j dest ($+ k 1)))
        dest)))


(define $read-macro?
  (lambda (lst)
    (and ($pair? lst)
         ($length1? ($cdr lst))
         (if ($eq? ($car lst) 'quote)
             "'"
             (if ($eq? ($car lst) 'quasiquote)
                 "`"
                 (if ($eq? ($car lst) 'unquote)
                     ","
                     (if ($eq? ($car lst) 'unquote-splicing)
                         ",@"
                         #f)))))))

(define $length1?
  (lambda (lst)
    (and ($pair? lst)
         ($null? ($cdr lst)))))

(define $read-macro-body
  (lambda (lst)
    ($car ($cdr lst))))

(define $out
  (lambda (str col output)
    (and col
         (output str)
         ($+ col ($string-length str)))))

(define $spaces
  (lambda (n col output)
    (if ($> n 0)
        (if ($>= n 8)
            ($spaces ($- n 8) ($out "        " col output) output)
            ($spaces ($- n 1) ($out " " col output) output))
        col)))

(define $indent
  (lambda (align col output)
    (and col
         (if ($< align col)
             (and ($out "\n" col output)
                  ($spaces align 0 output))
             ($spaces ($- align col) col output)))))

(define $wr-sexpr
  (lambda (obj col style output)
    (if ($eq? style 'display)
        ($wr-list obj col style output)
        (let ((prefix ($read-macro? obj)))
          (if prefix
              ($wr ($read-macro-body obj) ($out prefix col output) style output)
              (if ($eq? style 'write)
                  ($wr-list obj col style output)
                  ($wr-list-pretty obj col style output)))))))

(define $wr-list-pretty
  (lambda (lst col style output)
    (let ((limit ($- 70 col)))
      (let ((str ($object->string lst (if ($< limit 0) 0 limit))))
        (if ($< ($string-length str) limit)
            ($out str col output)
            (let ((head ($car lst))
                  (rest ($cdr lst)))
              (if ($symbol? head)
                  (if (and ($pair? rest)
                           (or ($eq? head 'lambda)
                               ($eq? head 'let)
                               ($eq? head 'let*)
                               ($eq? head 'letrec)
                               ($eq? head 'define)
                               ($eq? head 'define-macro)
                               ($eq? head 'match)))
                      (let ((col2
                             ($wr head
                                  ($out "(" col output)
                                  style
                                  output)))
                        (let ((col3
                               ($wr ($car rest)
                                    ($out " " col2 output)
                                    style
                                    output)))
                          ($wr-list-aux
                           ($cdr rest)
                           col3
                           ($+ col 2)
                           style
                           output)))
                      (if ($<= ($string-length ($symbol->string head)) 5)
                          (let ((col4
                                 ($wr head
                                      ($out "(" col output)
                                      style
                                      output)))
                            ($wr-list-aux
                             rest
                             col4
                             (and col4 ($+ col4 1))
                             style
                             output))
                          ($wr-list lst col style output)))
                  ($wr-list lst col style output))))))))

(define $wr-list
  (lambda (lst col style output)
    (if ($pair? lst)
        ($wr-list-aux ($cdr lst)
                      (and col ($wr ($car lst)
                                    ($out "(" col output) style output))
                      (and col ($+ col 1))
                      style
                      output)
        ($out "()" col output))))

(define $wr-list-aux
  (lambda (lst col align style output)
    (and col
         (if ($pair? lst)
             ($wr-list-aux ($cdr lst)
                           ($wr ($car lst)
                                (if ($eq? style 'pretty)
                                    ($indent align col output)
                                    ($out " " col output))
                                style
                                output)
                           align
                           style
                           output)
             (if ($null? lst)
                 ($out ")"
                       col
                       output)
                 ($out ")"
                       ($wr lst ($out " . " col output) style output)
                       output))))))

(define $wr-char
  (lambda (obj col style output)
    (if ($eq? style 'display)
        ($out ($make-string 1 obj) col output)
        ($out (if ($= ($char->integer obj) 32)
                  "space"
                  (if ($= ($char->integer obj) 10)
                      "newline"
                      ($make-string 1 obj)))
              ($out "#\\" col output)
              output))))

(define $wr-string
  (lambda (obj col style output)
    (if ($eq? style 'display)
        ($out obj col output)
        ($out "\""
              ($wr-string-aux obj 0 0 ($out "\"" col output) output)
              output))))

(define $wr-string-aux
  (lambda (str i j col output)
    (if ($< j ($string-length str))
        (let ((c ($string-ref str j)))
          (if (or ($char=? c #\")
                  ($char=? c #\\))
              ($wr-string-aux
               str
               j
               ($+ j 1)
               ($out "\\"
                     ($out ($substring str i j) col output)
                     output)
               output)
              (if ($char=? c #\newline)
                  ($wr-string-aux
                   str
                   ($+ j 1)
                   ($+ j 1)
                   ($out "\\n"
                         ($out ($substring str i j) col output)
                         output)
                   output)
                  ($wr-string-aux
                   str
                   i
                   ($+ j 1)
                   col
                   output))))
        ($out ($substring str i j) col output))))

(define $wr-vector
  (lambda (obj col style output)
    ($wr ($vector->list obj)
         ($out "#" col output)
         style
         output)))

(define $wr
  (lambda (obj col style output)
    (if ($pair? obj)
        ($wr-sexpr obj col style output)
        (if ($null? obj)
            ($wr-list obj col style output)
            (if ($char? obj)
                ($wr-char obj col style output)
                (if ($string? obj)
                    ($wr-string obj col style output)
                    (if ($vector? obj)
                        ($wr-vector obj col style output)
                        (if ($boolean? obj)
                            ($out (if obj "#t" "#f") col output)
                            (if ($number? obj)
                                ($out ($number->string obj) col output)
                                (if ($symbol? obj)
                                    ($out ($symbol->string obj) col output)
                                    (if ($procedure? obj)
                                        ($out "#<procedure>" col output)
                                        ($out "#<unknown>" col output))))))))))))

(define $object->string
  (lambda (obj limit)
    (let ((result ""))
      (begin
        ($wr obj
             0
             'write
             (lambda (str)
               (begin
                 (set! result ($string-append result str))
                 ($< ($string-length result) limit))))
        (and ($>= ($string-length result) limit)
             (begin
               (set! result ($substring result 0 limit))
               (and ($>= ($- limit 1) 0)
                    (begin
                      ($string-set! result ($- limit 1) #\.)
                      (and ($>= ($- limit 2) 0)
                           (begin
                             ($string-set! result ($- limit 2) #\.)
                             (and ($>= ($- limit 3) 0)
                                  ($string-set! result ($- limit 3) #\.))))))))
        result))))

(define $write-char
  (lambda (c)
    ($write-u8 ($char->integer c))))

(define $write-string
  (lambda (str)
    ($write-string-aux str 0)))

(define $write-string-aux
  (lambda (str i)
    (if ($< i ($string-length str))
        (begin
          ($write-char ($string-ref str i))
          ($write-string-aux str ($+ i 1)))
        #f)))

(define $newline
  (lambda ()
    ($write-char ($integer->char 10))))

(define $display
  (lambda (obj)
    ($wr obj 0 'display (lambda (str) (begin ($write-string str) #t)))))

(define $write
  (lambda (obj)
    ($wr obj 0 'write (lambda (str) (begin ($write-string str) #t)))))

(define println
  (lambda (obj)
    (begin
      ($display obj)
      ($newline))))

(define $pretty-print
  (lambda (obj)
    (begin
      ($wr obj 0 'pretty (lambda (str) (begin ($write-string str) #t)))
      ($newline))))


