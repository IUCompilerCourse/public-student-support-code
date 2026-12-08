#lang racket
(require "utilities.rkt")
(require "arch.rkt")
(provide interp-Creg)

;; An interpreter for C in which some locations are registers: the
;; output of lower-calls, where calls pass their arguments and results
;; in registers,
;;
;;   (Assign (Reg 'rdi) a)       and, in the callee,   (Assign (Var 'x) (Reg 'rdi))
;;   (Assign (Reg 'rax) (Call f (list (Reg 'rdi))))
;;   (Assign (Var 'y) (Reg 'rax))
;;
;; and the output of register allocation, where each variable is
;; replaced by its home: a register or a stack location (Deref 'rbp -16).
;;
;; Registers are global, shared by caller and callee. Stack locations
;; are local to a call, like variables. A call preserves the
;; callee-saved registers and destroys the caller-saved ones except the
;; one it writes, so that reading a value that was kept in a
;; caller-saved register across a call is an error.
;;
;; C-class is the interpreter class of the C language without
;; registers (interp-Cvar-class, interp-Cif-class, ...). arch gives
;; the register tables (see arch.rkt). A statement is a call if it
;; calls a function, if it is collect, or if it applies one of the
;; runtime primitives (call-prims): the primitives that instruction
;; selection turns into calls to the runtime.

(define ((interp-Creg C-class arch [call-prims (set 'read 'exit)]) p)
  (define functions?
    (method-in-interface? 'call-function (class->interface C-class)))
  (define class (interp-Creg-mixin C-class arch call-prims))
  (send (new (if functions? (interp-Creg-fun-mixin class arch) class))
        interp-program p))

;; A stack location is local to a call, like a variable.
(define (deref->var e)
  (match e
    [(Deref r n) (Var (string->symbol (format "~a(%~a)" n r)))]))

(define (interp-Creg-mixin super-class arch call-prims)
  (class super-class
    (super-new)
    (field [regs (make-hash)])

    (define (call? s)
      (match s
        [(or (Collect _) (Call _ _) (Assign _ (Call _ _))) #t]
        [(or (Prim op _) (Assign _ (Prim op _))) (set-member? call-prims op)]
        [else #f]))

    (define/override ((interp_exp env) e)
      (match e
        [(Reg r)
         (hash-ref regs r
                   (lambda ()
                     (error 'interp-Creg "%~a is read before it is written, ~a"
                            r "or after a call destroyed it")))]
        [(Deref r n) ((super interp_exp env) (deref->var e))]
        [else ((super interp_exp env) e)]))

    (define/override ((interp-stmt env) s)
      (define saved (hash-copy regs))
      (define new-env
        (match s
          [(Assign (Reg r) e)
           (hash-set! regs r ((interp_exp env) e))
           env]
          [(Assign (? Deref? d) e)
           ((super interp-stmt env) (Assign (deref->var d) e))]
          [else ((super interp-stmt env) s)]))
      (when (call? s)
        (define result (hash-copy regs))
        (hash-clear! regs)
        (for ([(r v) (in-hash saved)]
              #:unless (memq r (arch-caller-save arch)))
          (hash-set! regs r v))
        (match s
          [(Assign (Reg r) e) (hash-set! regs r (hash-ref result r))]
          [else (void)]))
      new-env)

    (define/override (interp-program p)
      (hash-clear! regs)
      (super interp-program p))
    ))

;; A function finds its arguments in the argument registers. The
;; program puts them there before a call. When the interpreter itself
;; calls a function (a proxy's read or write function in the gradual
;; language), the interpreter puts them there.
(define (interp-Creg-fun-mixin super-class arch)
  (class super-class
    (super-new)
    (inherit-field regs)

    (define/override (call-function fun arg-vals ast)
      (match ast
        [(or (Call _ _) (TailCall _ _)) (void)]
        [else
         (for ([r (arch-arg-registers arch)] [v arg-vals])
           (hash-set! regs r v))])
      (super call-function fun arg-vals ast))
    ))
