(define-macro twice (lambda (e) (list 'begin e e)))
;#f
(twice 1)
;1
