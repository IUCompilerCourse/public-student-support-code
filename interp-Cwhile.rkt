#lang racket
(require "utilities.rkt")
(require "interp-Lwhile.rkt")
(require "interp-Cvar.rkt")
(require "interp-Cif.rkt")
(provide interp-Cwhile interp-Cwhile-mixin interp-Cwhile-class)

(define (interp-Cwhile-mixin super-class)
  (class super-class
    (super-new)
    (inherit interp_exp); call-function

    #;(define/override (apply-closure fun-val arg-vals e)
      (let ([f (vector-ref fun-val 0)])
        (call-function f (cons fun-val arg-vals) e)))
    
    (define/override ((interp-stmt env) s)
      (match s
        [(Prim op es)
         ((interp_exp env) s)
         env]
        [(Assign (Var x) e)
         (dict-set env x (box ((interp_exp env) e)))]
        [else ((super interp-stmt env) s)]))

    ))

(define interp-Cwhile-class (interp-Cwhile-mixin
                     (interp-Cif-mixin
                      (interp-Cvar-mixin
                       interp-Lwhile-class))))

(define (interp-Cwhile p)
  (send (new interp-Cwhile-class) interp-program p))
