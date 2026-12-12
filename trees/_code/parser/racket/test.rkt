#lang racket

(require rackunit data/monad data/applicative megaparsack megaparsack/text "struct.rkt" "table.rkt")

(define (parse-all parser input)
  (parse-result! (parse-string (do [result <- parser] eof/p (pure result)) input)))

(check-equal? (parse-all struct-def/p "struct P { int x; struct P next; }")
              (CStructDef "P" '(("int" "x") ((struct "P") "next"))))
(check-equal? (parse-all struct-def/p "struct P { stuff x; }")
              (CStructDef "P" '(("stuff" "x"))))
(check-equal? (parse-all expr/p "1 + 2 * 3") '(#\+ 1 (#\* 2 3)))
(check-equal? (parse-all expr/p "8 - 2 - 1") '(#\- (#\- 8 2) 1))
(check-equal? (parse-all expr/p "2 ^ 3 ^ 2") '(#\^ 2 (#\^ 3 2)))
(check-equal? (parse-all expr/p "1 + 2 * 3 ^ 2") '(#\+ 1 (#\* 2 (#\^ 3 2))))
(check-exn exn:fail? (λ () (parse-all expr/p "1 2")))
(check-equal? (parse-all expr/p "1") 1)
(check-exn exn:fail? (λ () (parse-all (or/p (string/p "<=") (string/p "<")) "< 2")))
(check-equal? (parse-all (do [op <- (or/p (try/p (string/p "<=")) (string/p "<"))] (char/p #\space) (string/p "2") (pure op)) "< 2") "<")
