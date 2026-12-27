(define-macro (assert cnd)
              `(or ,cnd
                   (error 
                     "Failed:" ,cnd )))


