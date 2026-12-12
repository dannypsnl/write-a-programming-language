#lang racket

(require data/monad data/applicative megaparsack megaparsack/text)
(provide struct-def/p (struct-out CStructDef))

(struct CStructDef (name fields) #:transparent)

(define lexeme/p (many/p space/p))
(define (keyword/p keyword)
  (do (string/p keyword)
    lexeme/p
    (pure keyword)))
(define identifier/p
  (do [id <- (many+/p letter/p)]
    lexeme/p
    (pure (list->string id))))
(define type/p
  (do [check-struct <- (or/p (try/p (keyword/p "struct")) void/p)]
    [typ <- identifier/p]
    (pure (if (equal? check-struct "struct") (list 'struct typ) typ))))

(define struct-field/p
  (do [field <- (list/p type/p identifier/p)]
    (char/p #\;)
    lexeme/p
    (pure field)))
(define struct-def/p
  (do (keyword/p "struct")
    [name <- identifier/p]
    (char/p #\{)
    lexeme/p
    [fields <- (many/p struct-field/p)]
    (char/p #\})
    (pure (CStructDef name fields))))
