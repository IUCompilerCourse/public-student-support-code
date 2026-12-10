#lang racket
(require "utilities.rkt")
(require "interp-Llambda.rkt")
(provide interp-poly interp-poly-class)

;; Instantiation is a no-op because the interpreter ignores types.
(define interp-poly-class
  (class interp-Llambda-class
    (super-new)

    (define/override ((interp_exp env) e)
      (match e
        [(Inst e ty ts) ((interp_exp env) e)]
        [else ((super interp_exp env) e)]))

    (define/override (interp-def d)
      (match d
        [(Generic ts d) (super interp-def d)]
        [else (super interp-def d)]))

    ))

(define (interp-poly p)
  (send (new interp-poly-class) interp-program p))
