;; Test 1 : peek-char regarde le premier caractère
($println (char->integer (peek-char)))

;; Test 2 : read-char récupère le même caractère
($println (char->integer (read-char)))

;; Test 3 : read-char passe au caractère suivant
($println (char->integer (read-char)))

;; Test 4 : peek-char regarde le troisième caractère
($println (char->integer (peek-char)))

;; Test 5 : read-char récupère le troisième caractère
($println (char->integer (read-char)))

;97
;97
;98
;99
;99
