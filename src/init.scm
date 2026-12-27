;; init.scm -- runs at startup, after the builtins and the expander are loaded.
;; Load order: builtins -> expander -> init.scm -> user program

;; special forms implemented as source-to-source transformations:
($eval-define-global-macro 'and          $expand-and)
($eval-define-global-macro 'or           $expand-or)
($eval-define-global-macro 'let          $expand-let)
($eval-define-global-macro 'let*         $expand-let*)
($eval-define-global-macro 'match        $expand-match)
($eval-define-global-macro 'define       $expand-define)
($eval-define-global-macro 'define-macro $expand-define-macro)

;; for expansion of match form:
($eval-define-global-var '$match-failed  $match-failed)
($eval-define-global-var '$pair?         $eval-non-closure-pair?)
($eval-define-global-var '$car           (lambda (x) ($car x)))
($eval-define-global-var '$cdr           (lambda (x) ($cdr x)))
($eval-define-global-var '$equal?        (lambda (x y) ($equal? x y)))

;; standard procedures:
($eval-define-global-var 'eq?            (lambda (x y) ($eq? x y)))
($eval-define-global-var 'equal?         (lambda (x y) ($equal? x y)))

($eval-define-global-var 'null?          (lambda (x) ($null? x)))

($eval-define-global-var 'boolean?       (lambda (x) ($boolean? x)))
($eval-define-global-var 'not            (lambda (x) ($eq? #f x)))

($eval-define-global-var 'procedure?     $eval-procedure?)

($eval-define-global-var 'pair?          $eval-non-closure-pair?)
($eval-define-global-var 'cons           (lambda (x y) ($cons x y)))
($eval-define-global-var 'car            (lambda (x) ($car x)))
($eval-define-global-var 'cdr            (lambda (x) ($cdr x)))
($eval-define-global-var 'set-car!       (lambda (x y) ($set-car! x y)))
($eval-define-global-var 'set-cdr!       (lambda (x y) ($set-cdr! x y)))

($eval-define-global-var 'number?        (lambda (x) ($number? x)))
($eval-define-global-var '+              (lambda (x y) ($+ x y)))
($eval-define-global-var '-              (lambda (x y) ($- x y)))
($eval-define-global-var '*              (lambda (x y) ($* x y)))
($eval-define-global-var 'quotient       (lambda (x y) ($quotient x y)))
($eval-define-global-var 'remainder      (lambda (x y) ($remainder x y)))
($eval-define-global-var '=              (lambda (x y) ($= x y)))
($eval-define-global-var '<              (lambda (x y) ($< x y)))
($eval-define-global-var '>              (lambda (x y) ($> x y)))
($eval-define-global-var '<=             (lambda (x y) ($<= x y)))
($eval-define-global-var '>=             (lambda (x y) ($>= x y)))

($eval-define-global-var 'char?          (lambda (x) ($char? x)))
($eval-define-global-var 'integer->char  (lambda (x) ($integer->char x)))
($eval-define-global-var 'char->integer  (lambda (x) ($char->integer x)))
($eval-define-global-var 'char=?         (lambda (x y) ($char=? x y)))
($eval-define-global-var 'char<?         (lambda (x y) ($char<? x y)))
($eval-define-global-var 'char>?         (lambda (x y) ($char>? x y)))
($eval-define-global-var 'char<=?        (lambda (x y) ($char<=? x y)))
($eval-define-global-var 'char>=?        (lambda (x y) ($char>=? x y)))

($eval-define-global-var 'string?        (lambda (x) ($string? x)))
($eval-define-global-var 'make-string    (lambda (x y) ($make-string x y)))
($eval-define-global-var 'string-length  (lambda (x) ($string-length x)))
($eval-define-global-var 'string-ref     (lambda (x y) ($string-ref x y)))
($eval-define-global-var 'string-set!    (lambda (x y z) ($string-set! x y z)))

($eval-define-global-var 'vector?        (lambda (x) ($vector? x)))
($eval-define-global-var 'make-vector    (lambda (x y) ($make-vector x y)))
($eval-define-global-var 'vector-length  (lambda (x) ($vector-length x)))
($eval-define-global-var 'vector-ref     (lambda (x y) ($vector-ref x y)))
($eval-define-global-var 'vector-set!    (lambda (x y z) ($vector-set! x y z)))

($eval-define-global-var 'symbol?        (lambda (x) ($symbol? x)))
($eval-define-global-var 'string->symbol (lambda (x) ($string->symbol x)))
($eval-define-global-var 'symbol->string (lambda (x) ($symbol->string x)))

($eval-define-global-var 'read-u8        (lambda () ($read-u8)))
($eval-define-global-var 'write-u8       (lambda (x) ($write-u8 x)))
($eval-define-global-var 'println        (lambda (x) ($println x)))

($eval-define-global-var 'assq           $assq)
($eval-define-global-var 'memq           $memq)
($eval-define-global-var 'append         $append)
($eval-define-global-var 'map            $map)
($eval-define-global-var 'apply          $apply)
($eval-define-global-var 'number->string $number->string)
($eval-define-global-var 'string->number $string->number)
($eval-define-global-var 'gensym         $gensym)
($eval-define-global-var 'string-append  $string-append)

($eval-define-global-var 'eval           $eval)

($eval '(define list (lambda lst lst)))

