#lang racket

(require data/monad data/applicative megaparsack megaparsack/text)
(provide expr/p)

(define lexeme/p (many/p space/p))

(define factor/p
  (do [expr <- integer/p]
    lexeme/p
    (pure expr)))
(define (fold-left-associative e es)
  (foldl (λ (op+rhs lhs)
           (match op+rhs
             [(list op rhs) (list op lhs rhs)]))
         e es))
(define (fold-right-associative e es)
  (match es
    ['() e]
    [(cons (list op rhs) rest) (list op e (fold-right-associative rhs rest))]))
(define (binary/p high-level/p associativity op-list)
  (do [e <- high-level/p]
    [es <- (many/p (do [op <- (one-of/p op-list)]
                     lexeme/p
                     [e <- high-level/p]
                     (pure (list op e))))]
    (pure (match associativity
            ['left (fold-left-associative e es)]
            ['right (fold-right-associative e es)]))))
(define (table/p base/p levels)
  (match levels
    ['() base/p]
    [(cons (cons associativity op-list) rest)
     (table/p (binary/p base/p associativity op-list) rest)]))
(define expr/p
  (table/p factor/p
           '((right #\^)
             (left #\* #\/)
             (left #\+ #\-))))
