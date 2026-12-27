(define (read)
  (let ((c (peek-char-non-whitespace)))
    (cond ((eof-object? c)
           c)
          ((char=? c #\.)
           (read-char) ;skip "."
           (read-symbol-starting-with-dot))
          ((char=? c #\()
           (read-char) ;; skip "("
           (read-list))
          ((char=? c #\#)
           (read-char) ;;skip "#"
           (let ((next (peek-char)))
             (cond
               ((eqv? next #\\)
                (begin
                  (read-char) ;; skip "\"
                  (read-character)))
               ((eqv? next #\()
                (read-char) ;;skip "("
                (read-vector))
               (else
                 (read-bool)))))
          ((char=? c #\")
           (read-char) ;;skip "\""
           (read-string))
          ((char=? c #\')
           (read-char) ;; skip "'"
           (let ((d (read)))
            (cond 
              ((eof-object? d)
               (error "Unexpected EOF after '"))
              ((vector? d)
               d)
              (else
               (list 'quote d)))))
          (else
           (read-char) ;; skip first char
           (let ((s (list->string (cons c (read-symbol)))))
             (or (string->number s)
                 (string->symbol s)))))))


;;===============list parser===================

(define (read-list)
  (let ((c (peek-char-non-whitespace)))
    (cond ((eof-object? c)
           (error "Unexpected EOF while reading list"))
          ((char=? c #\))
           (read-char)                      ; skip ")"
           '())
          (else
           (let ((first (read)))
             (cons first (read-list-tail)))))))

(define (read-list-tail)
  (let ((c (peek-char-non-whitespace)))
    (cond ((eof-object? c)
           (error "Unexpected EOF while reading list"))
          ((char=? c #\))
           (read-char)      ; skip ")"
           '())
          ((char=? c #\.)  
           (read-char)
           (let ((next (peek-char))) 
             (cond
               ((char=? next #\space) ; doted list
                (read-improper-list-tail))
               ((delimiter? next) 
                  (error "Unexpected EOF while reading list"))
               (else ;symbol starting with dot 
                 (read-symbol-starting-with-dot)))))
          (else
           (let ((next (read)))
             (cons next (read-list-tail)))))))


;;===========symbol/bool/char/string/vector parsers ================
(define (read-symbol)
  (let ((c (peek-char)))
    (if (delimiter? c)
        '()
        (begin
          (read-char)
          (cons c (read-symbol))))))

(define (read-bool)
  (let ((c (read-char)))
    (cond
      ((char=? c #\f)
       #f)
      ((char=? c #\t)
       #t)
      (else
        (error "Invalid bool Token" c)
        ))))


(define (read-character)
  (let ((c (read-char)))
    (cond
      ((eof-object? c)
       (error "EOF reached while reading character"))
      ((and (char-alphabetic? c)
            (let ((n (peek-char)))
              (and (char? n) (char-alphabetic? n))))
       (let loop ((chars (list c)))
         (let ((n (peek-char)))
           (if (and (char? n) (char-alphabetic? n))
               (begin (read-char) (loop (cons n chars)))
               (let ((name (list->string (reverse chars))))
                 (cond ((string=? name "newline") #\newline)
                       ((string=? name "space")   #\space)
                       ((string=? name "tab")     #\tab)
                       ((string=? name "return")  #\return)
                       ((string=? name "nul")     #\nul)
                       (else (error "Unknown character name" name))))))))
      (else c))))

(define (read-string)
  (let ((str ""))
    (letrec ((get-next-char
              (lambda (prev)
                (lambda (curr)
                  (cond
                   ((eof-object? curr)
                    (error "EOF reached while reading string"))
                   ((and (char=? curr #\\) (not (char=? prev #\\)))
                    ((get-next-char curr) (read-char)))
                   ((or (not (char=? curr #\"))
                        (char=? prev #\\))
                    (set! str (string-append str
                                             (string (if (char=? prev #\\)
                                                       (case curr
                                                         ((#\n) #\newline)
                                                         ((#\t) #\tab)
                                                         ((#\r) #\return)
                                                         (else curr))
                                                       curr))))
                    ((get-next-char #\nul) (read-char))))))))
      ((get-next-char #\") (read-char)))
    str))

(define (read-vector)
  (let loop ((items '()))
    (let ((c (peek-char-non-whitespace)))
      (cond
        ((eof-object? c)
          (error "EOF reached while reading vector"))
        ((char=? c #\))
         (read-char)
         (list->vector (reverse items)))
        (else
          (loop (cons (read) items)))))))
  
;;==================utility functions==============

(define (peek-char-non-whitespace)
  (let ((c (peek-char)))
    (cond ((eof-object? c) c)
          ((char<=? c #\space)
           (read-char)
           (peek-char-non-whitespace))
          ((char=? c #\;)
           (read-char)
           (skip-comment)
           (peek-char-non-whitespace))
          (else c))))

(define (skip-comment)
  (let loop ((c (read-char)))
    (unless (or (eof-object? c)
                (char=? c #\newline))
      (loop (read-char)))))

(define (delimiter? c)
  (or (eof-object? c)
      (char<=? c #\space)
      (char=? c #\() (char=? c #\))
      (char=? c #\;) (char=? c #\")))

(define (read-symbol-starting-with-dot)
  (let ((next (peek-char)))
    (if (delimiter? next)
      (error "Missplaced dot")
      (let ((s (list->string (cons #\. (read-symbol)))))
        (string->symbol s)))))

(define (read-improper-list-tail)
  (let ((tail (read)))
    (if (eof-object? tail)
      (error "Unexpected EOF after dot")
      (let ((close (peek-char-non-whitespace)))
        (if (and (char? close) (char=? close #\)))
          (read-char)  
          (error "Expected ')' after list tail"))))
    tail))

