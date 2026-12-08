#lang racket
;; The register tables of a target architecture: what the passes that
;; run before instruction selection (lower-calls and register
;; allocation) need to know about it.
;;
;; The allocatable registers come in two sets: the full set, and a
;; minimal set that makes small programs spill, for examples and tests
;; (run-tests.rkt --small-register-set). Only the allocatable
;; registers change. The argument registers are fixed by the calling
;; convention, which the runtime's C functions follow.
;;
;; A register that is not allocatable gets a negative color: the
;; reserved registers have fixed ones, and so does any other register
;; that may appear in C (an argument register that is not
;; allocatable). Such a register can interfere with variables, but no
;; variable is assigned to it.

(provide (struct-out arch) x86 use-small-register-set!
         arch-registers-for-alloc arch-caller-save-for-alloc
         arch-callee-save-for-alloc arch-register->color)

(struct arch
  (caller-save
   callee-save
   ;; scratch registers for instruction selection, the root stack,
   ;; stack and frame pointers, with their (negative) colors
   reserved-colors
   arg-registers          ; in the order of the calling convention
   return-register
   tail-call-register     ; holds the target of a tail call
   frame-pointer
   root-stack-register
   ;; in order of preference
   full-registers-for-alloc
   minimal-registers-for-alloc
   ;; whether an integer can be an instruction's immediate operand
   fits-in-immediate?))

(define x86
  (arch '(rax rcx rdx rsi rdi r8 r9 r10 r11)
        '(rsp rbp rbx r12 r13 r14 r15)
        '((rax . -1) (rsp . -2) (rbp . -3) (r11 . -4) (r15 . -5))
        '(rdi rsi rdx rcx r8 r9)
        'rax
        'rax
        'rbp
        'r15
        '(rcx rdx rsi rdi r8 r9 r10 rbx r12 r13 r14)
        '(rsi rdi rbx)
        ;; a sign-extended 32-bit immediate
        (lambda (n) (and (<= (- (expt 2 31)) n) (< n (expt 2 31))))))

(define small-register-set #f)

(define (use-small-register-set! flag)
  (set! small-register-set flag))

(define (arch-registers-for-alloc a)
  (if small-register-set
      (arch-minimal-registers-for-alloc a)
      (arch-full-registers-for-alloc a)))

(define (arch-caller-save-for-alloc a)
  (filter (lambda (r) (memq r (arch-caller-save a)))
          (arch-registers-for-alloc a)))

(define (arch-callee-save-for-alloc a)
  (filter (lambda (r) (memq r (arch-callee-save a)))
          (arch-registers-for-alloc a)))

(define (arch-register->color a r)
  (define alloc (arch-registers-for-alloc a))
  (define reserved (arch-reserved-colors a))
  (define others
    (sort (remove* (append alloc (dict-keys reserved))
                   (append (arch-caller-save a) (arch-callee-save a)))
          symbol<?))
  (cond [(index-of alloc r)]
        [(dict-ref reserved r #f)]
        [else (- (apply min (dict-values reserved)) 1 (index-of others r))]))
