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

(provide (struct-out arch) x86 riscv target-arch current-arch
         use-minimal-set-of-registers!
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

;; RV64 with the standard calling convention. Instruction selection and
;; patching use t0, t1 and t2 as scratch registers. The return register
;; a0 is also the first argument register, so a tail call jumps through
;; t0. a0 comes first in the allocation order.
(define riscv
  (arch '(ra t0 t1 t2 t3 t4 t5 t6 a0 a1 a2 a3 a4 a5 a6 a7)
        '(sp fp s1 s2 s3 s4 s5 s6 s7 s8 s9 s10 s11)
        '((t0 . -1) (sp . -2) (fp . -3) (t1 . -4) (s11 . -5) (t2 . -6))
        '(a0 a1 a2 a3 a4 a5 a6 a7)
        'a0
        't0
        'fp
        's11
        '(a0 a1 a2 a3 a4 a5 a6 a7 t3 t4 t5 t6 s1 s2 s3 s4 s5 s6 s7 s8 s9 s10)
        '(a0 a1 s1)
        ;; a sign-extended 12-bit immediate
        (lambda (n) (and (<= (- (expt 2 11)) n) (< n (expt 2 11))))))

(define arches `((x86 . ,x86) (riscv . ,riscv)))

;; The architecture that the compiler generates code for: 'x86 (the
;; default) or 'riscv. A compiler for RISC-V says so in compiler.rkt:
;;
;;   (target-arch 'riscv)
;;
;; compile-file then prints RISC-V, and compiler-tests links the
;; program with runtime.c by clang and runs it with qemu.
(define target-arch
  (make-parameter 'x86
                  (lambda (a)
                    (unless (assq a arches)
                      (error 'target-arch "expected one of ~a, not ~a"
                             (dict-keys arches) a))
                    a)))

;; The register tables of the target architecture, for example
;; (arch-arg-registers (current-arch)).
(define (current-arch) (dict-ref arches (target-arch)))

(define small-register-set #f)

(define (use-minimal-set-of-registers! flag)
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
