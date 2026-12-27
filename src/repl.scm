(define (repl)
  (begin
    ($display "> ")
    (if ($eof-object? ($peek-char-non-whitespace))
        #f
        (let ((result ($eval (read))))
          (begin ($pretty-print result) (repl))))))
(repl)
