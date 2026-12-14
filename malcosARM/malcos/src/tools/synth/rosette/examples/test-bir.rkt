#lang rosette/safe

(require rosette/lib/destruct) ; Value destructuring library.
(require rosette/lib/synthax)
(require racket/match)

(require "utils.rkt")

(provide R1 R2 R3)
(define R1 0)
(define R2 1)
(define R3 2)

(define regs (list R1 R2 R3))

(define (bv* name size)
  (define-symbolic $name size)
  name)

(struct NOT (b))
(struct AND (b1 b2))
(struct OR (b1 b2))
(struct EQ (b1 b2))
(struct BOOL (b))
(struct BS (bs))
(struct REG (r) #:transparent)          ; Register value.
(struct MEM (addr val) #:transparent)

(define-struct runbvals (val))
(struct run (registers memory runbvals)
  #:constructor-name make-run
  #:transparent)

(struct IF (pred expr) #:transparent)
(struct BEXP (be) #:transparent)
(struct BExp_Const (bv))
; (struct BExp_MemConst (bit1 bit2))
(struct BExp_Den (bvar))
(struct BVar (bs))
(struct BExp_Cast (bcast be sz))
(struct BExp_UnaryExp (buo be))
(struct BExp_BinExp (bo be1 be2))
(struct BExp_BinPred (bp be1 be2))
(struct BExp_MemEq (be1 be2))
(struct BExp_IfThenElse (bcond bet bef))
(struct BExp_Load (bem beaddr bend sz))
(struct BExp_Store (bem beaddr bend beval))

(define BIExp_And bvand)
(define BIExp_Or bvor)
(define BIExp_Xor bvxor)
(define BIExp_Plus bvadd)
(define BIExp_Minus bvsub)
(define BIExp_Mult bvmul)
(define BIExp_Div bvudiv)
(define BIExp_SignedDiv bvsdiv)
(define BIExp_Mod bvmul)
(define BIExp_SignedMod bvsmod)
(define BIExp_LeftShift bvshl)
(define BIExp_RightShift bvlshr)
(define BIExp_SignedRightShift bvashr)

(define Bit1 (bitvector 1))
(define Bit8 (bitvector 8))
(define Bit16 (bitvector 16))
(define Bit32 (bitvector 32))
(define Bit64 (bitvector 64))
(define Bit128 (bitvector 128))

(define BIExp_Equal bveq)
(define BIExp_NotEqual (lambda (a b) (not (bveq a b))))
(define BIExp_LessThan bvult)
(define BIExp_SignedLessThan bvslt)
(define BIExp_LessOrEqual bvule)
(define BIExp_SignedLessOrEqual bvsle)

(define BIExp_UnsignedCast (lambda (x t) (let ((size-x (bv-size x))
                                               (ts (bitvector-size t)))
                                           (if (>= size-x ts)
                                               (extract (- ts 1) 0 x)
                                               (zero-extend x t)))))
(define BIExp_SignedCast (lambda (x t) (let ((size-x (bv-size x))
                                             (ts (bitvector-size t)))
                                         (if (>= size-x ts)
                                             (extract (- ts 1) 0 x)
                                             (sign-extend x t)))))
(define BIExp_HighCast (lambda (x t) (let ((size-x (bv-size x))
                                           (ts (bitvector-size t)))
                                       (if (>= size-x ts)
                                           (extract (- size-x 1) ts x)
                                           (concat (bv 0 (- ts size-x)) x)))))
(define BIExp_LowCast (lambda (x t) (let ((size-x (bv-size x))
                                          (ts (bitvector-size t)))
                                      (if (>= size-x ts)
                                          (extract (- ts 1) 0 x)
                                          (concat (bv 0 (- ts size-x)) x)))))

(define BIExp_ChangeSign bvneg)
(define BIExp_Not bvnot)
; (define BIExp_CLZ ()) ; Count Leading Zeros
; (define BIExp_CLS ()) ; Count Leading Sign bits

(struct BEnd_BigEndian ())
(struct BEnd_LittleEndian ())
(struct BEnd_NoEndian ())


(define-grammar (birexp)
  [bexpr (BEXP (bexp))]
  [bexp
   (choose
    (BExp_Const (?? Bit64))
    ;(BExp_MemConst (bir_immtype_t) (bir_immtype_t))
    (BExp_Den (BVar (REG (reg))))
    (BExp_Cast (bcast) (bexp) (bimmt))
    (BExp_UnaryExp (buop) (bexp))
    (BExp_BinExp (bop) (bexp) (bexp))
    (BExp_BinPred (bpred) (bexp) (bexp))
    ;(BExp_MemEq (bexp) (bexp))
    (BExp_IfThenElse (bexp) (bexp) (bexp))
    (BExp_Load (BExp_Den (BVar "MEM")) (bexp) BEnd_LittleEndian Bit64)
    ;(BExp_Store (bexp) (bexp) (bendi) (bexp))
    )]
  [bop
   (choose BIExp_And BIExp_Or BIExp_Xor BIExp_Plus BIExp_Minus
           BIExp_Mult BIExp_Div BIExp_SignedDiv BIExp_Mod BIExp_SignedMod
           BIExp_LeftShift BIExp_RightShift BIExp_SignedRightShift)]
  [bpred
   (choose BIExp_Equal BIExp_NotEqual BIExp_LessThan
           BIExp_SignedLessThan BIExp_LessOrEqual BIExp_SignedLessOrEqual)]
  [buop
   (choose (BIExp_ChangeSign) (BIExp_Not))]
           ;BIExp_CLZ BIExp_CLS)]
  [bcast
   (choose BIExp_UnsignedCast BIExp_SignedCast
           BIExp_HighCast BIExp_LowCast)]
  [bimmt
   (choose Bit1 Bit8 Bit16 Bit32 Bit64 Bit128)]
  [reg
   (choose R1 R2 R3)]
  )

(define (band bconst bexpr)
  (destruct bexpr
    [(BEXP be) (BEXP (BExp_BinExp BIExp_And be bconst))]
    [_ (log-error "Invalid expression") #f]))

(define EMPTY (list '()))

(define (eval expr xstate)
  ; (log-debug "[eval]")
  (destruct expr
    [(BEXP be) (eval-bexpr be xstate)]
    [_ EMPTY]))

(define (eval-bvar bvar)
  (destruct bvar
            [(BVar var) (destruct var
                                  [(REG r) r]
                                  [b (log-error "Invalid BVar register") (log-error b) #f])]
            [b (log-error "Invalid BVar variable") (log-error b) #f]
            ))

(define (eval-bexpr be xstate)
  (destruct be
            [(BExp_Const b) b]
            ; ((BExp_MemConst) (expr) (expr))]
            [(BExp_Den bvar) (eval-reg (eval-bvar bvar) xstate)]
            [(BExp_Cast bcast be bt) (bcast (eval-bexpr be xstate) bt)]
            [(BExp_UnaryExp buop be) (buop (eval-bexpr be xstate))]
            [(BExp_BinExp bop be1 be2) (bop (eval-bexpr be1 xstate) (eval-bexpr be2 xstate))]
            [(BExp_BinPred bp be1 be2) (bp (eval-bexpr be1 xstate) (eval-bexpr be2 xstate))]
            ; ((BExp_MemEq) (bir_exp) (bir_exp))
            [(BExp_IfThenElse bc bet bef) (if (eval-bexpr (BExp_BinPred BIExp_Equal bc (BExp_Const (bv 0 Bit64))) xstate)
                                            (eval-bexpr bef xstate) (eval-bexpr bet xstate))]
            [(BExp_Load bmem baddr bend bt) (eval-mem (eval-bexpr baddr xstate) xstate)]
            ; ((BExp_Store) (expr) (expr))
            [b (log-error "Invalid expression") (log-error b) #f]
            ))

(define (eval-mem addr xstate)
  (define (lookup-mem addr memory)
    (findf (lambda (mem)
             (match mem
               [(MEM a v) (eq? a addr)]
               ['() #f]
               [r (log-error "Invalid expression") (log-error r) #f]
               ))
           memory))
  (define (get-mem-val mem)
    (match mem
      [(MEM _ v) v]
      [r (log-error "Invalid expression") (log-error r) #f]
      ))
  (get-mem-val (lookup-mem addr (run-memory xstate))))

(define (eval-reg reg xstate)
  ; (log-debug "[eval-reg]")
  (define r (vector-ref (run-registers xstate) reg))
  (destruct r
            [(REG b) b]
            [b (log-error "Invalid BVar register") (log-error b) #f]))

(define (obs expr xstate)
  ; (log-debug "[obs]")
  (eval expr xstate))

(define (obs-equal expr xstate1 xstate2)
  (equal? (obs expr xstate1) (obs expr xstate2)))

(define (diff r r_ expr)
  (define (obs-differ? obs1 obs2)
    (not (obs-equal expr obs1 obs2)))

  (define (compare-elements idx)
    (if (>= idx (length r))
        #f
        (or (obs-differ? (list-ref r idx) (list-ref r_ idx))
            (compare-elements (+ idx 1)))))

  (compare-elements 0))

(define (diff1 r r_ expr idx)
  (define (obs-differ? obs1 obs2)
    (not (obs-equal expr obs1 obs2)))

  (obs-differ? (list-ref r idx) (list-ref r_ idx))
  )

(define (obs-differ-idx r r_ idx1 idx2)
  (not (equal? (list-ref (run-runbvals (list-ref r idx1)) idx2)
               (list-ref (run-runbvals (list-ref r_ idx1)) idx2)))
  )

(define (diff2 r r_ expr idx idx1 idx2)
  (or (diff1 r r_ expr idx) (obs-differ-idx r r_ idx1 idx2)))
  ;(obs-differ-idx r r_ idx1 idx2))

(define r0_0 (make-run	 ; Registers
              (vector
               (REG (bv 136 (bitvector 64)))
               (REG (bv 0 (bitvector 64)))
               (REG (bv 106 (bitvector 64))))

              ; Memory
              (list
               (MEM (bv 0 (bitvector 64)) (bv 1 (bitvector 64)))
               (MEM (bv 80 (bitvector 64)) (bv 2 (bitvector 64))))

              ; Obs
              (list
              (bv 2 (bitvector 64))
              )))

(define r0_1 (make-run	 ; Registers
              (vector
               (REG (bv 136 (bitvector 64)))
               (REG (bv 0 (bitvector 64)))
               (REG (bv 0 (bitvector 64))))

              ; Memory
              (list '())

              ; Obs
              (list '())
              ))

(define r0 (list r0_0 r0_1))

(define r1_0 (make-run	 ; Registers
              (vector
               (REG (bv 136 (bitvector 64)))
               (REG (bv 0 (bitvector 64)))
               (REG (bv 106 (bitvector 64))))

              ; Memory
              (list
               (MEM (bv 0 (bitvector 64)) (bv 1 (bitvector 64)))
               (MEM (bv 80 (bitvector 64)) (bv 12 (bitvector 64))))

              ; Obs
              (list
              (bv 2 (bitvector 64))
              )))

(define r1_1 (make-run	 ; Registers
              (vector
               (REG (bv 136 (bitvector 64)))
               (REG (bv 0 (bitvector 64)))
               (REG (bv 0 (bitvector 64))))

              ; Memory
              (list '())

              ; Obs
              (list '())
              ))

(define r1 (list r1_0 r1_1))


(define (lookup-reg name list-of-regs)
  (findf (lambda (r)
           (match r
             [(REG (cons n v)) (eq? name n)]
             [r (log-error "Invalid expression") (log-error r) #f]
             ))
         list-of-regs))
(define (get-reg-val reg)
  (match reg
    [(REG (cons _ v)) v]
    [r (log-error "Invalid expression") (log-error r) #f]
    ))

(define (bv-size x)
   (define xl (bitvector->bits x))
  (length xl))

(define test? #f)

(provide log-test)
(define (log-test . messages)
  (when test?
    (apply printf "[TEST]: ~a\n" messages)))

(when test?
    (begin
      (define r0_test (make-run	 ; Registers
              (vector
               (REG (bv 136 (bitvector 64)))	; Register: R1
               (REG (bv 0 (bitvector 64)))	; Register: R2
               (REG (bv 106 (bitvector 64))))	; Register: R3

              ; Memory
              (list
               (MEM (bv 0 (bitvector 64)) (bv 1 (bitvector 64)))
               (MEM (bv 80 (bitvector 64)) (bv 2 (bitvector 64))))

              ; Obs
              (list
              (bv 2 (bitvector 64))
              )))
;
(define my-bir-exp0 (BEXP (BExp_Const (bv 42 Bit64))))
(define e0 (eval my-bir-exp0 r0_test))
(log-test e0)
(assert (eq? (bv 42 (bitvector 64)) e0))
;
(define my-bir-exp1_0 (BExp_Const (bv 42 Bit64)))
(define my-bir-exp1_1 (BExp_Den (BVar (REG R1))))
(define my-bir-exp1 (BEXP (BExp_BinExp BIExp_Xor my-bir-exp1_0 my-bir-exp1_1)))
(define e1 (eval my-bir-exp1 r0_test))
(log-test e1)
(assert (eq? (bv 162 (bitvector 64)) e1))
;
(define my-bir-exp2_0 (BExp_BinPred BIExp_LessOrEqual (BExp_Den (BVar (REG R3))) (BExp_Den (BVar (REG R1)))))
(define my-bir-exp2 (BEXP my-bir-exp2_0))
(define e2 (eval my-bir-exp2 r0_test))
(log-test e2)
(assert (eq? #t e2))
;
(define my-bir-exp3_0 (BExp_Const (bv 42 Bit64)))
(define my-bir-exp3_1 (BExp_Den (BVar (REG R1))))
(define my-bir-exp3_2 (BExp_Den (BVar (REG R3))))
(define my-bir-exp3_3 (BExp_BinExp BIExp_Plus my-bir-exp3_1 my-bir-exp3_2))
(define my-bir-exp3 (BEXP (BExp_IfThenElse my-bir-exp3_0 my-bir-exp3_3 my-bir-exp3_2)))
(define e3 (eval my-bir-exp3 r0_test))
(log-test e3)
(assert (eq? (bv 242 (bitvector 64)) e3))
;
(define my-bir-exp4_0 (BExp_UnaryExp BIExp_Not (BExp_Den (BVar (REG R1)))))
(define my-bir-exp4 (BEXP my-bir-exp4_0))
(define e4 (eval my-bir-exp4 r0_test))
(log-test e4)
(assert (eq? (bv 18446744073709551479 (bitvector 64)) e4))
;
(define my-bir-exp5_0 (BExp_BinPred BIExp_NotEqual (BExp_Den (BVar (REG R1))) (BExp_Const (bv 136 Bit64))))
(define my-bir-exp5 (BEXP my-bir-exp5_0))
(define e5 (eval my-bir-exp5 r0_test))
(log-test e5)
(assert (eq? #f e5))
;
(define my-bir-exp6_0 (BExp_Cast BIExp_UnsignedCast (BExp_Const (bv 65535 Bit64)) Bit8))
(define my-bir-exp6 (BEXP my-bir-exp6_0))
(define e6 (eval my-bir-exp6 r0_test))
(log-test e6)
(assert (eq? (bv 255 (bitvector 8)) e6))
;
(define my-bir-exp7_0 (BExp_Cast BIExp_UnsignedCast (BExp_Den (BVar (REG R3))) Bit128))
(define my-bir-exp7 (BEXP my-bir-exp7_0))
(define e7 (eval my-bir-exp7 r0_test))
(log-test e7)
(assert (eq? (bv 106 (bitvector 128)) e7))
;
(define my-bir-exp8_0 (BExp_Cast BIExp_SignedCast (BExp_Const (bv 128 Bit8)) Bit1))
(define my-bir-exp8 (BEXP my-bir-exp8_0))
(define e8 (eval my-bir-exp8 r0_test))
(log-test e8)
(assert (eq? (bv 0 (bitvector 1)) e8))
;
(define my-bir-exp9_0 (BExp_Load (BExp_Den (BVar "MEM")) (BExp_Const (bv 0 Bit64)) BEnd_LittleEndian Bit64))
(define my-bir-exp9 (BEXP my-bir-exp9_0))
(define e9 (eval my-bir-exp9 r0_test))
(log-test e9)
(assert (eq? (bv 1 (bitvector 64)) e9))
;
(define my-bir-exp10_0 (BExp_BinExp BIExp_Minus (BExp_Den (BVar (REG R1))) (BExp_Const (bv 56 Bit64))))
(define my-bir-exp10_1 (BExp_Load (BExp_Den (BVar "MEM")) my-bir-exp10_0 BEnd_LittleEndian Bit64))
(define my-bir-exp10 (BEXP my-bir-exp10_1))
(define e10 (eval my-bir-exp10 r0_test))
(log-test e10)
(assert (eq? (bv 2 (bitvector 64)) e10))
;
(define my-bir-exp11_0 (BExp_BinExp BIExp_Minus (BExp_Den (BVar (REG R3))) (BExp_Const (bv 26 Bit64))))
(define my-bir-exp11_1 (BExp_Load (BExp_Den (BVar "MEM")) my-bir-exp11_0 BEnd_LittleEndian Bit64))
(define my-bir-exp11_2 (BExp_BinExp BIExp_Minus (BExp_Const (bv 2 Bit64)) my-bir-exp11_1))
(define my-bir-exp11_3 (BExp_Load (BExp_Den (BVar "MEM")) my-bir-exp11_2 BEnd_LittleEndian Bit64))
(define my-bir-exp11 (BEXP my-bir-exp11_3))
(define e11 (eval my-bir-exp11 r0_test))
(log-test e11)
(assert (eq? (bv 1 (bitvector 64)) e11))
;
(define my-bir-exp12_0 (BExp_Cast BIExp_HighCast (BExp_Const (bv 17536 Bit16)) Bit8))
(define my-bir-exp12 (BEXP my-bir-exp12_0))
(define e12 (eval my-bir-exp12 r0_test))
(log-test e12)
(assert (eq? (bv 68 (bitvector 8)) e12))
)
;
(define my-bir-exp13_0 (BExp_Cast BIExp_HighCast (BExp_Const (bv 128 Bit8)) Bit16))
(define my-bir-exp13 (BEXP my-bir-exp13_0))
(define e13 (eval my-bir-exp13 r0_test))
(log-test e13)
(assert (eq? (bv 128 (bitvector 16)) e13))
;
(define my-bir-exp14_0 (BExp_Cast BIExp_LowCast (BExp_Const (bv 128 Bit16)) Bit8))
(define my-bir-exp14 (BEXP my-bir-exp14_0))
(define e14 (eval my-bir-exp14 r0_test))
(log-test e14)
(assert (eq? (bv 128 (bitvector 8)) e14))
;
(define my-bir-exp15_0 (BExp_Cast BIExp_LowCast (BExp_Const (bv 128 Bit8)) Bit16))
(define my-bir-exp15 (BEXP my-bir-exp15_0))
(define e15 (eval my-bir-exp15 r0_test))
(log-test e15)
(assert (eq? (bv 128 (bitvector 16)) e15))
)


(define-grammar (index)
  [i (?? integer?)]
)

(define myexpr (birexp #:depth 3))
(define idx (index #:depth 3))
(define idx2 (index #:depth 3))
(define idx3 (index #:depth 3))
(define start-time (current-seconds))
(define sol (solve (assert (diff2 r0 r1 myexpr idx idx2 idx3))))
(define end-time (current-seconds))
(print-forms sol)
(printf "Time taken: ~a seconds\n" (- end-time start-time))

