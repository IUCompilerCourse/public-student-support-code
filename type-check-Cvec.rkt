#lang racket
(require "utilities.rkt")
(require "type-check-Cwhile.rkt")
(require "type-check-Lvec.rkt")
(provide type-check-Cvec type-check-Cvec-class)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; type-check-Cvec

(define type-check-Cvec-class
  (class (type-check-vec-mixin type-check-Cwhile-class)
    (super-new)
    (inherit type-check-exp)

    (define/override ((type-check-stmt env) s)
      (match s
        [(Collect size) (void)]
        [(Prim 'vector-set! (list vec index rhs))
         ((type-check-exp env) s)]
        [else ((super type-check-stmt env) s)]))
    
    ))

(define (type-check-Cvec p)
  (send (new type-check-Cvec-class) type-check-program p))


  
