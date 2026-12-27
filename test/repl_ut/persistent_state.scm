(define counter 0)
;#f
(define inc (lambda () (set! counter (+ counter 1)) counter))
;#f
(inc)
;1
(inc)
;2
