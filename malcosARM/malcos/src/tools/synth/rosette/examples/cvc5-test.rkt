#lang rosette

; ----------------- CORE ------------------ ;
(require rosette/lib/destruct) ; Value destructuring library.
(require rosette/lib/synthax)
(require racket/match)
(require racket/cmdline)
(require racket/sandbox)

(define debug? #f)

(command-line
 #:once-each
 [("-d" "--debug") "Debugging mode" (set! debug? #t)])

(define ProcState_C 0)
(define ProcState_N 1)
(define ProcState_V 2)
(define ProcState_Z 3)
(define SP_EL0 4)
(define R0 5)
(define R1 6)
(define R2 7)
(define R3 8)
(define R4 9)
(define R5 10)
(define R6 11)
(define R7 12)
(define R8 13)
(define R9 14)
(define R10 15)
(define R11 16)
(define R12 17)
(define R13 18)
(define R14 19)
(define R15 20)
(define R16 21)
(define R17 22)
(define R18 23)
(define R19 24)
(define R20 25)
(define R21 26)
(define R22 27)
(define R23 28)
(define R24 29)
(define R25 30)
(define R26 31)
(define R27 32)
(define R28 33)
(define R29 34)
(define R30 35)
(define ip 36)


(struct REG (r) #:transparent)          ; Register value.
(struct OPERAND (op) #:transparent)     ; Operand value.
(struct MEM (addr val) #:transparent)

(define-struct runops (val))
(struct run (registers memory addr runops)
  #:constructor-name make-run
  #:transparent)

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
  [operand (OPERAND (choose 0 1 2 3 4 5))]
  [bexp
   (choose
    (operand)
    (BExp_Const (?? Bit64))
    (BExp_Den (BVar (REG (reg))))
    ;(BExp_Cast (bcast) (bexp) (bimmt))
    ;(BExp_UnaryExp (buop) (bexp))
    (BExp_BinExp BIExp_RightShift (bexp) (bexp))
    (BExp_BinPred BIExp_Equal (bexp) (bexp))
    ;(BExp_IfThenElse (bexp) (bexp) (bexp))
    ;(BExp_Load (BExp_Den (BVar "MEM")) (bexp) BEnd_LittleEndian Bit64)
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
   (choose ProcState_C ProcState_N ProcState_V ProcState_Z SP_EL0
           ;R0 R1 R2 R3 R4 R5 R6 R7 R8 R9 R10 R11 R12 R13 R14 R15 R16 R17
           ;R18 R19 R20 R21 R22 R23 R24 R25 R26 R27 R28 R29 R30
           )]
  )

(provide log-debug)
(define (log-debug . messages)
  (apply printf "[DEBUG]: ~a\n" messages))

(provide log-error)
(define (log-error . messages)
  (apply printf "[ERROR]: ~a\n" messages))

(define EMPTY (list '()))

(define (eval expr xstate)
  ; (log-debug "[eval]")
  (destruct expr
    [(BEXP be) (eval-bexpr be xstate)]
    [_ EMPTY]))

(define (eval-operand oper xstate)
  (define op (vector-ref (run-runops xstate) oper))
  (destruct op
            [(OPERAND b) b]
            ;[b (log-error "Invalid OPERAND") (log-error b) #f]
            [else #f]))

(define (eval-bvar bvar)
  (destruct bvar
            [(BVar var) (destruct var
                                  [(REG r) r]
                                  [b (log-error "Invalid BVar register") (log-error b) #f])]
            [b (log-error "Invalid BVar variable") (log-error b) #f]
            ))

(define (eval-bexpr be xstate)
  (destruct be
            [(OPERAND op) (eval-operand op xstate)]
            [(BExp_Const b) b]
            [(BExp_Den bvar) (eval-reg (eval-bvar bvar) xstate)]
            [(BExp_Cast bcast be bt) (bcast (eval-bexpr be xstate) bt)]
            [(BExp_UnaryExp buop be) (buop (eval-bexpr be xstate))]
            [(BExp_BinExp bop be1 be2) (bop (eval-bexpr be1 xstate) (eval-bexpr be2 xstate))]
            [(BExp_BinPred bp be1 be2) (bp (eval-bexpr be1 xstate) (eval-bexpr be2 xstate))]
            [(BExp_IfThenElse bc bet bef) (if (eval-bexpr (BExp_BinPred BIExp_Equal bc (BExp_Const (bv 0 Bit64))) xstate)
                                            (eval-bexpr bef xstate) (eval-bexpr bet xstate))]
            [(BExp_Load bmem baddr bend bt) (eval-mem (eval-bexpr baddr xstate) xstate)]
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

(define (no-diff1 r r_ expr idx)
  (define (obs-differ? obs1 obs2)
    (obs-equal expr obs1 obs2))

  (obs-differ? (list-ref r idx) (list-ref r_ idx))
  )

(define (obs-differ-idx r r_ idx1 idx2)
  (not (equal? (list-ref (run-runops (list-ref r idx1)) idx2)
               (list-ref (run-runops (list-ref r_ idx1)) idx2)))
  )

(define (diff2 r r_ expr idx idx1 idx2)
  (or (diff1 r r_ expr idx) (obs-differ-idx r r_ idx1 idx2)))
  ;(obs-differ-idx r r_ idx1 idx2))

(define (diff3 r r_ expr idx idx1 idx2)
  (define (obs-differ-ops r r_ idx)
    (define (obs-differ? obs1 obs2)
      (not (obs-equal expr obs1 obs2)))

    (obs-differ? (list-ref r idx) (list-ref r_ idx))
    )
  
  (obs-differ-ops r r_ idx))

#|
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
|#

(define (bv-size x)
   (define xl (bitvector->bits x))
  (length xl))

(define-grammar (index)
  [i (?? integer?)]
)
; ------------- END-CORE ------------------ ;


; Instruction: add     x29, x2, x25
(define c51-r0_0 (make-run	 ; Registers
	                 (vector-immutable
                    (REG (bv 0 (bitvector 8)))	; Register: ProcState_C
                    (REG (bv 0 (bitvector 8)))	; Register: ProcState_N
                    (REG (bv 0 (bitvector 8)))	; Register: ProcState_V
                    (REG (bv 0 (bitvector 8)))	; Register: ProcState_Z
                    (REG (bv 0 (bitvector 64)))	; Register: SP_EL0
                    (REG (bv 0 (bitvector 64)))	; Register: R0
                    (REG (bv 0 (bitvector 64)))	; Register: R1
                    (REG (bv 0 (bitvector 64)))	; Register: R2
                    (REG (bv 9223372038767359736 (bitvector 64)))	; Register: R3
                    (REG (bv 0 (bitvector 64)))	; Register: R4
                    (REG (bv 0 (bitvector 64)))	; Register: R5
                    (REG (bv 0 (bitvector 64)))	; Register: R6
                    (REG (bv 0 (bitvector 64)))	; Register: R7
                    (REG (bv 0 (bitvector 64)))	; Register: R8
                    (REG (bv 0 (bitvector 64)))	; Register: R9
                    (REG (bv 0 (bitvector 64)))	; Register: R10
                    (REG (bv 18428729677331906392 (bitvector 64)))	; Register: R11
                    (REG (bv 0 (bitvector 64)))	; Register: R12
                    (REG (bv 0 (bitvector 64)))	; Register: R13
                    (REG (bv 0 (bitvector 64)))	; Register: R14
                    (REG (bv 0 (bitvector 64)))	; Register: R15
                    (REG (bv 0 (bitvector 64)))	; Register: R16
                    (REG (bv 0 (bitvector 64)))	; Register: R17
                    (REG (bv 18014398527312032 (bitvector 64)))	; Register: R18
                    (REG (bv 0 (bitvector 64)))	; Register: R19
                    (REG (bv 0 (bitvector 64)))	; Register: R20
                    (REG (bv 0 (bitvector 64)))	; Register: R21
                    (REG (bv 0 (bitvector 64)))	; Register: R22
                    (REG (bv 0 (bitvector 64)))	; Register: R23
                    (REG (bv 0 (bitvector 64)))	; Register: R24
                    (REG (bv 0 (bitvector 64)))	; Register: R25
                    (REG (bv 0 (bitvector 64)))	; Register: R26
                    (REG (bv 0 (bitvector 64)))	; Register: R27
                    (REG (bv 9223372037091885696 (bitvector 64)))	; Register: R28
                    (REG (bv 0 (bitvector 64)))	; Register: R29
                    (REG (bv 0 (bitvector 64)))	; Register: R30
                    (REG (bv 4194304 (bitvector 64)))	; Register: ip
                    )

	                 ; Memory
                   (vector-immutable
                    )

	                 ; Instruction Address
                   (bv 4194304 (bitvector 64))

	                 ; Operands
                   (vector-immutable
                    (OPERAND (bv 0 (bitvector 64)))
                    (OPERAND (bv 0 (bitvector 64)))
                    (OPERAND (bv 0 (bitvector 64)))
                    (OPERAND (bv 0 (bitvector 64)))
                    )
))

; Instruction: and     x29, x22, x18
(define c51-r0_1 (make-run	 ; Registers
	                 (vector-immutable
                    (REG (bv 0 (bitvector 8)))	; Register: ProcState_C
                    (REG (bv 0 (bitvector 8)))	; Register: ProcState_N
                    (REG (bv 0 (bitvector 8)))	; Register: ProcState_V
                    (REG (bv 0 (bitvector 8)))	; Register: ProcState_Z
                    (REG (bv 0 (bitvector 64)))	; Register: SP_EL0
                    (REG (bv 0 (bitvector 64)))	; Register: R0
                    (REG (bv 0 (bitvector 64)))	; Register: R1
                    (REG (bv 0 (bitvector 64)))	; Register: R2
                    (REG (bv 9223372038767359736 (bitvector 64)))	; Register: R3
                    (REG (bv 0 (bitvector 64)))	; Register: R4
                    (REG (bv 0 (bitvector 64)))	; Register: R5
                    (REG (bv 0 (bitvector 64)))	; Register: R6
                    (REG (bv 0 (bitvector 64)))	; Register: R7
                    (REG (bv 0 (bitvector 64)))	; Register: R8
                    (REG (bv 0 (bitvector 64)))	; Register: R9
                    (REG (bv 0 (bitvector 64)))	; Register: R10
                    (REG (bv 18428729677331906392 (bitvector 64)))	; Register: R11
                    (REG (bv 0 (bitvector 64)))	; Register: R12
                    (REG (bv 0 (bitvector 64)))	; Register: R13
                    (REG (bv 0 (bitvector 64)))	; Register: R14
                    (REG (bv 0 (bitvector 64)))	; Register: R15
                    (REG (bv 0 (bitvector 64)))	; Register: R16
                    (REG (bv 0 (bitvector 64)))	; Register: R17
                    (REG (bv 18014398527312032 (bitvector 64)))	; Register: R18
                    (REG (bv 0 (bitvector 64)))	; Register: R19
                    (REG (bv 0 (bitvector 64)))	; Register: R20
                    (REG (bv 0 (bitvector 64)))	; Register: R21
                    (REG (bv 0 (bitvector 64)))	; Register: R22
                    (REG (bv 0 (bitvector 64)))	; Register: R23
                    (REG (bv 0 (bitvector 64)))	; Register: R24
                    (REG (bv 0 (bitvector 64)))	; Register: R25
                    (REG (bv 0 (bitvector 64)))	; Register: R26
                    (REG (bv 0 (bitvector 64)))	; Register: R27
                    (REG (bv 9223372037091885696 (bitvector 64)))	; Register: R28
                    (REG (bv 0 (bitvector 64)))	; Register: R29
                    (REG (bv 0 (bitvector 64)))	; Register: R30
                    (REG (bv 4194308 (bitvector 64)))	; Register: ip
                    )

	                 ; Memory
                   (vector-immutable
                    )

	                 ; Instruction Address
                   (bv 4194308 (bitvector 64))

	                 ; Operands
                   (vector-immutable
                    (OPERAND (bv 0 (bitvector 64)))
                    (OPERAND (bv 18014398527312032 (bitvector 64)))
                    (OPERAND (bv 0 (bitvector 64)))
                    (OPERAND (bv 0 (bitvector 64)))
                    )
))

; Instruction: add     x8, x3, x6
(define c51-r0_2 (make-run	 ; Registers
	                 (vector-immutable
                    (REG (bv 0 (bitvector 8)))	; Register: ProcState_C
                    (REG (bv 0 (bitvector 8)))	; Register: ProcState_N
                    (REG (bv 0 (bitvector 8)))	; Register: ProcState_V
                    (REG (bv 0 (bitvector 8)))	; Register: ProcState_Z
                    (REG (bv 0 (bitvector 64)))	; Register: SP_EL0
                    (REG (bv 0 (bitvector 64)))	; Register: R0
                    (REG (bv 0 (bitvector 64)))	; Register: R1
                    (REG (bv 0 (bitvector 64)))	; Register: R2
                    (REG (bv 9223372038767359736 (bitvector 64)))	; Register: R3
                    (REG (bv 0 (bitvector 64)))	; Register: R4
                    (REG (bv 0 (bitvector 64)))	; Register: R5
                    (REG (bv 0 (bitvector 64)))	; Register: R6
                    (REG (bv 0 (bitvector 64)))	; Register: R7
                    (REG (bv 0 (bitvector 64)))	; Register: R8
                    (REG (bv 0 (bitvector 64)))	; Register: R9
                    (REG (bv 0 (bitvector 64)))	; Register: R10
                    (REG (bv 18428729677331906392 (bitvector 64)))	; Register: R11
                    (REG (bv 0 (bitvector 64)))	; Register: R12
                    (REG (bv 0 (bitvector 64)))	; Register: R13
                    (REG (bv 0 (bitvector 64)))	; Register: R14
                    (REG (bv 0 (bitvector 64)))	; Register: R15
                    (REG (bv 0 (bitvector 64)))	; Register: R16
                    (REG (bv 0 (bitvector 64)))	; Register: R17
                    (REG (bv 18014398527312032 (bitvector 64)))	; Register: R18
                    (REG (bv 0 (bitvector 64)))	; Register: R19
                    (REG (bv 0 (bitvector 64)))	; Register: R20
                    (REG (bv 0 (bitvector 64)))	; Register: R21
                    (REG (bv 0 (bitvector 64)))	; Register: R22
                    (REG (bv 0 (bitvector 64)))	; Register: R23
                    (REG (bv 0 (bitvector 64)))	; Register: R24
                    (REG (bv 0 (bitvector 64)))	; Register: R25
                    (REG (bv 0 (bitvector 64)))	; Register: R26
                    (REG (bv 0 (bitvector 64)))	; Register: R27
                    (REG (bv 9223372037091885696 (bitvector 64)))	; Register: R28
                    (REG (bv 0 (bitvector 64)))	; Register: R29
                    (REG (bv 0 (bitvector 64)))	; Register: R30
                    (REG (bv 4194312 (bitvector 64)))	; Register: ip
                    )

	                 ; Memory
                   (vector-immutable
                    )

	                 ; Instruction Address
                   (bv 4194312 (bitvector 64))

	                 ; Operands
                   (vector-immutable
                    (OPERAND (bv 0 (bitvector 64)))
                    (OPERAND (bv 9223372038767359736 (bitvector 64)))
                    (OPERAND (bv 0 (bitvector 64)))
                    (OPERAND (bv 9223372038767359736 (bitvector 64)))
                    )
))

; Instruction: cmp     x4, x16
(define c51-r0_3 (make-run	 ; Registers
	                 (vector-immutable
                    (REG (bv 0 (bitvector 8)))	; Register: ProcState_C
                    (REG (bv 0 (bitvector 8)))	; Register: ProcState_N
                    (REG (bv 0 (bitvector 8)))	; Register: ProcState_V
                    (REG (bv 0 (bitvector 8)))	; Register: ProcState_Z
                    (REG (bv 0 (bitvector 64)))	; Register: SP_EL0
                    (REG (bv 0 (bitvector 64)))	; Register: R0
                    (REG (bv 0 (bitvector 64)))	; Register: R1
                    (REG (bv 0 (bitvector 64)))	; Register: R2
                    (REG (bv 9223372038767359736 (bitvector 64)))	; Register: R3
                    (REG (bv 0 (bitvector 64)))	; Register: R4
                    (REG (bv 0 (bitvector 64)))	; Register: R5
                    (REG (bv 0 (bitvector 64)))	; Register: R6
                    (REG (bv 0 (bitvector 64)))	; Register: R7
                    (REG (bv 9223372038767359736 (bitvector 64)))	; Register: R8
                    (REG (bv 0 (bitvector 64)))	; Register: R9
                    (REG (bv 0 (bitvector 64)))	; Register: R10
                    (REG (bv 18428729677331906392 (bitvector 64)))	; Register: R11
                    (REG (bv 0 (bitvector 64)))	; Register: R12
                    (REG (bv 0 (bitvector 64)))	; Register: R13
                    (REG (bv 0 (bitvector 64)))	; Register: R14
                    (REG (bv 0 (bitvector 64)))	; Register: R15
                    (REG (bv 0 (bitvector 64)))	; Register: R16
                    (REG (bv 0 (bitvector 64)))	; Register: R17
                    (REG (bv 18014398527312032 (bitvector 64)))	; Register: R18
                    (REG (bv 0 (bitvector 64)))	; Register: R19
                    (REG (bv 0 (bitvector 64)))	; Register: R20
                    (REG (bv 0 (bitvector 64)))	; Register: R21
                    (REG (bv 0 (bitvector 64)))	; Register: R22
                    (REG (bv 0 (bitvector 64)))	; Register: R23
                    (REG (bv 0 (bitvector 64)))	; Register: R24
                    (REG (bv 0 (bitvector 64)))	; Register: R25
                    (REG (bv 0 (bitvector 64)))	; Register: R26
                    (REG (bv 0 (bitvector 64)))	; Register: R27
                    (REG (bv 9223372037091885696 (bitvector 64)))	; Register: R28
                    (REG (bv 0 (bitvector 64)))	; Register: R29
                    (REG (bv 0 (bitvector 64)))	; Register: R30
                    (REG (bv 4194316 (bitvector 64)))	; Register: ip
                    )

	                 ; Memory
                   (vector-immutable
                    )

	                 ; Instruction Address
                   (bv 4194316 (bitvector 64))

	                 ; Operands
                   (vector-immutable
                    (OPERAND (bv 0 (bitvector 8)))
                    (OPERAND (bv 0 (bitvector 8)))
                    (OPERAND (bv 0 (bitvector 8)))
                    (OPERAND (bv 0 (bitvector 8)))
                    (OPERAND (bv 0 (bitvector 64)))
                    (OPERAND (bv 0 (bitvector 64)))
                    )
))

; Instruction: b.ne    #0x400014
(define c51-r0_4 (make-run	 ; Registers
	                 (vector-immutable
                    (REG (bv 1 (bitvector 8)))	; Register: ProcState_C
                    (REG (bv 0 (bitvector 8)))	; Register: ProcState_N
                    (REG (bv 0 (bitvector 8)))	; Register: ProcState_V
                    (REG (bv 1 (bitvector 8)))	; Register: ProcState_Z
                    (REG (bv 0 (bitvector 64)))	; Register: SP_EL0
                    (REG (bv 0 (bitvector 64)))	; Register: R0
                    (REG (bv 0 (bitvector 64)))	; Register: R1
                    (REG (bv 0 (bitvector 64)))	; Register: R2
                    (REG (bv 9223372038767359736 (bitvector 64)))	; Register: R3
                    (REG (bv 0 (bitvector 64)))	; Register: R4
                    (REG (bv 0 (bitvector 64)))	; Register: R5
                    (REG (bv 0 (bitvector 64)))	; Register: R6
                    (REG (bv 0 (bitvector 64)))	; Register: R7
                    (REG (bv 9223372038767359736 (bitvector 64)))	; Register: R8
                    (REG (bv 0 (bitvector 64)))	; Register: R9
                    (REG (bv 0 (bitvector 64)))	; Register: R10
                    (REG (bv 18428729677331906392 (bitvector 64)))	; Register: R11
                    (REG (bv 0 (bitvector 64)))	; Register: R12
                    (REG (bv 0 (bitvector 64)))	; Register: R13
                    (REG (bv 0 (bitvector 64)))	; Register: R14
                    (REG (bv 0 (bitvector 64)))	; Register: R15
                    (REG (bv 0 (bitvector 64)))	; Register: R16
                    (REG (bv 0 (bitvector 64)))	; Register: R17
                    (REG (bv 18014398527312032 (bitvector 64)))	; Register: R18
                    (REG (bv 0 (bitvector 64)))	; Register: R19
                    (REG (bv 0 (bitvector 64)))	; Register: R20
                    (REG (bv 0 (bitvector 64)))	; Register: R21
                    (REG (bv 0 (bitvector 64)))	; Register: R22
                    (REG (bv 0 (bitvector 64)))	; Register: R23
                    (REG (bv 0 (bitvector 64)))	; Register: R24
                    (REG (bv 0 (bitvector 64)))	; Register: R25
                    (REG (bv 0 (bitvector 64)))	; Register: R26
                    (REG (bv 0 (bitvector 64)))	; Register: R27
                    (REG (bv 9223372037091885696 (bitvector 64)))	; Register: R28
                    (REG (bv 0 (bitvector 64)))	; Register: R29
                    (REG (bv 0 (bitvector 64)))	; Register: R30
                    (REG (bv 4194320 (bitvector 64)))	; Register: ip
                    )

	                 ; Memory
                   (vector-immutable
                    )

	                 ; Instruction Address
                   (bv 4194320 (bitvector 64))

	                 ; Operands
                   (vector-immutable
                    )
))

; Instruction: str     x0, [x28, x3]
(define c51-r0_5 (make-run	 ; Registers
	                 (vector-immutable
                    (REG (bv 1 (bitvector 8)))	; Register: ProcState_C
                    (REG (bv 0 (bitvector 8)))	; Register: ProcState_N
                    (REG (bv 0 (bitvector 8)))	; Register: ProcState_V
                    (REG (bv 1 (bitvector 8)))	; Register: ProcState_Z
                    (REG (bv 0 (bitvector 64)))	; Register: SP_EL0
                    (REG (bv 0 (bitvector 64)))	; Register: R0
                    (REG (bv 0 (bitvector 64)))	; Register: R1
                    (REG (bv 0 (bitvector 64)))	; Register: R2
                    (REG (bv 9223372038767359736 (bitvector 64)))	; Register: R3
                    (REG (bv 0 (bitvector 64)))	; Register: R4
                    (REG (bv 0 (bitvector 64)))	; Register: R5
                    (REG (bv 0 (bitvector 64)))	; Register: R6
                    (REG (bv 0 (bitvector 64)))	; Register: R7
                    (REG (bv 9223372038767359736 (bitvector 64)))	; Register: R8
                    (REG (bv 0 (bitvector 64)))	; Register: R9
                    (REG (bv 0 (bitvector 64)))	; Register: R10
                    (REG (bv 18428729677331906392 (bitvector 64)))	; Register: R11
                    (REG (bv 0 (bitvector 64)))	; Register: R12
                    (REG (bv 0 (bitvector 64)))	; Register: R13
                    (REG (bv 0 (bitvector 64)))	; Register: R14
                    (REG (bv 0 (bitvector 64)))	; Register: R15
                    (REG (bv 0 (bitvector 64)))	; Register: R16
                    (REG (bv 0 (bitvector 64)))	; Register: R17
                    (REG (bv 18014398527312032 (bitvector 64)))	; Register: R18
                    (REG (bv 0 (bitvector 64)))	; Register: R19
                    (REG (bv 0 (bitvector 64)))	; Register: R20
                    (REG (bv 0 (bitvector 64)))	; Register: R21
                    (REG (bv 0 (bitvector 64)))	; Register: R22
                    (REG (bv 0 (bitvector 64)))	; Register: R23
                    (REG (bv 0 (bitvector 64)))	; Register: R24
                    (REG (bv 0 (bitvector 64)))	; Register: R25
                    (REG (bv 0 (bitvector 64)))	; Register: R26
                    (REG (bv 0 (bitvector 64)))	; Register: R27
                    (REG (bv 9223372037091885696 (bitvector 64)))	; Register: R28
                    (REG (bv 0 (bitvector 64)))	; Register: R29
                    (REG (bv 0 (bitvector 64)))	; Register: R30
                    (REG (bv 4194324 (bitvector 64)))	; Register: ip
                    )

	                 ; Memory
                   (vector-immutable
                    )

	                 ; Instruction Address
                   (bv 4194324 (bitvector 64))

	                 ; Operands
                   (vector-immutable
                    (OPERAND (bv 0 (bitvector 64)))
                    (OPERAND (bv 2149693816 (bitvector 64)))
                    )
))

; Instruction: nop     
(define c51-r0_6 (make-run	 ; Registers
	                 (vector-immutable
                    (REG (bv 1 (bitvector 8)))	; Register: ProcState_C
                    (REG (bv 0 (bitvector 8)))	; Register: ProcState_N
                    (REG (bv 0 (bitvector 8)))	; Register: ProcState_V
                    (REG (bv 1 (bitvector 8)))	; Register: ProcState_Z
                    (REG (bv 0 (bitvector 64)))	; Register: SP_EL0
                    (REG (bv 0 (bitvector 64)))	; Register: R0
                    (REG (bv 0 (bitvector 64)))	; Register: R1
                    (REG (bv 0 (bitvector 64)))	; Register: R2
                    (REG (bv 9223372038767359736 (bitvector 64)))	; Register: R3
                    (REG (bv 0 (bitvector 64)))	; Register: R4
                    (REG (bv 0 (bitvector 64)))	; Register: R5
                    (REG (bv 0 (bitvector 64)))	; Register: R6
                    (REG (bv 0 (bitvector 64)))	; Register: R7
                    (REG (bv 9223372038767359736 (bitvector 64)))	; Register: R8
                    (REG (bv 0 (bitvector 64)))	; Register: R9
                    (REG (bv 0 (bitvector 64)))	; Register: R10
                    (REG (bv 18428729677331906392 (bitvector 64)))	; Register: R11
                    (REG (bv 0 (bitvector 64)))	; Register: R12
                    (REG (bv 0 (bitvector 64)))	; Register: R13
                    (REG (bv 0 (bitvector 64)))	; Register: R14
                    (REG (bv 0 (bitvector 64)))	; Register: R15
                    (REG (bv 0 (bitvector 64)))	; Register: R16
                    (REG (bv 0 (bitvector 64)))	; Register: R17
                    (REG (bv 18014398527312032 (bitvector 64)))	; Register: R18
                    (REG (bv 0 (bitvector 64)))	; Register: R19
                    (REG (bv 0 (bitvector 64)))	; Register: R20
                    (REG (bv 0 (bitvector 64)))	; Register: R21
                    (REG (bv 0 (bitvector 64)))	; Register: R22
                    (REG (bv 0 (bitvector 64)))	; Register: R23
                    (REG (bv 0 (bitvector 64)))	; Register: R24
                    (REG (bv 0 (bitvector 64)))	; Register: R25
                    (REG (bv 0 (bitvector 64)))	; Register: R26
                    (REG (bv 0 (bitvector 64)))	; Register: R27
                    (REG (bv 9223372037091885696 (bitvector 64)))	; Register: R28
                    (REG (bv 0 (bitvector 64)))	; Register: R29
                    (REG (bv 0 (bitvector 64)))	; Register: R30
                    (REG (bv 4194328 (bitvector 64)))	; Register: ip
                    )

	                 ; Memory
                   (vector-immutable
                    )

	                 ; Instruction Address
                   (bv 4194328 (bitvector 64))

	                 ; Operands
                   (vector-immutable
                    )
))

; Instruction: sub     x12, x22, x0
(define c51-r0_7 (make-run	 ; Registers
	                 (vector-immutable
                    (REG (bv 1 (bitvector 8)))	; Register: ProcState_C
                    (REG (bv 0 (bitvector 8)))	; Register: ProcState_N
                    (REG (bv 0 (bitvector 8)))	; Register: ProcState_V
                    (REG (bv 1 (bitvector 8)))	; Register: ProcState_Z
                    (REG (bv 0 (bitvector 64)))	; Register: SP_EL0
                    (REG (bv 0 (bitvector 64)))	; Register: R0
                    (REG (bv 0 (bitvector 64)))	; Register: R1
                    (REG (bv 0 (bitvector 64)))	; Register: R2
                    (REG (bv 9223372038767359736 (bitvector 64)))	; Register: R3
                    (REG (bv 0 (bitvector 64)))	; Register: R4
                    (REG (bv 0 (bitvector 64)))	; Register: R5
                    (REG (bv 0 (bitvector 64)))	; Register: R6
                    (REG (bv 0 (bitvector 64)))	; Register: R7
                    (REG (bv 9223372038767359736 (bitvector 64)))	; Register: R8
                    (REG (bv 0 (bitvector 64)))	; Register: R9
                    (REG (bv 0 (bitvector 64)))	; Register: R10
                    (REG (bv 18428729677331906392 (bitvector 64)))	; Register: R11
                    (REG (bv 0 (bitvector 64)))	; Register: R12
                    (REG (bv 0 (bitvector 64)))	; Register: R13
                    (REG (bv 0 (bitvector 64)))	; Register: R14
                    (REG (bv 0 (bitvector 64)))	; Register: R15
                    (REG (bv 0 (bitvector 64)))	; Register: R16
                    (REG (bv 0 (bitvector 64)))	; Register: R17
                    (REG (bv 18014398527312032 (bitvector 64)))	; Register: R18
                    (REG (bv 0 (bitvector 64)))	; Register: R19
                    (REG (bv 0 (bitvector 64)))	; Register: R20
                    (REG (bv 0 (bitvector 64)))	; Register: R21
                    (REG (bv 0 (bitvector 64)))	; Register: R22
                    (REG (bv 0 (bitvector 64)))	; Register: R23
                    (REG (bv 0 (bitvector 64)))	; Register: R24
                    (REG (bv 0 (bitvector 64)))	; Register: R25
                    (REG (bv 0 (bitvector 64)))	; Register: R26
                    (REG (bv 0 (bitvector 64)))	; Register: R27
                    (REG (bv 9223372037091885696 (bitvector 64)))	; Register: R28
                    (REG (bv 0 (bitvector 64)))	; Register: R29
                    (REG (bv 0 (bitvector 64)))	; Register: R30
                    (REG (bv 4194332 (bitvector 64)))	; Register: ip
                    )

	                 ; Memory
                   (vector-immutable
                    )

	                 ; Instruction Address
                   (bv 4194332 (bitvector 64))

	                 ; Operands
                   (vector-immutable
                    (OPERAND (bv 0 (bitvector 64)))
                    (OPERAND (bv 0 (bitvector 64)))
                    (OPERAND (bv 0 (bitvector 64)))
                    (OPERAND (bv 0 (bitvector 64)))
                    )
))

; Instruction: and     x25, x0, x14
(define c51-r0_8 (make-run	 ; Registers
	                 (vector-immutable
                    (REG (bv 1 (bitvector 8)))	; Register: ProcState_C
                    (REG (bv 0 (bitvector 8)))	; Register: ProcState_N
                    (REG (bv 0 (bitvector 8)))	; Register: ProcState_V
                    (REG (bv 1 (bitvector 8)))	; Register: ProcState_Z
                    (REG (bv 0 (bitvector 64)))	; Register: SP_EL0
                    (REG (bv 0 (bitvector 64)))	; Register: R0
                    (REG (bv 0 (bitvector 64)))	; Register: R1
                    (REG (bv 0 (bitvector 64)))	; Register: R2
                    (REG (bv 9223372038767359736 (bitvector 64)))	; Register: R3
                    (REG (bv 0 (bitvector 64)))	; Register: R4
                    (REG (bv 0 (bitvector 64)))	; Register: R5
                    (REG (bv 0 (bitvector 64)))	; Register: R6
                    (REG (bv 0 (bitvector 64)))	; Register: R7
                    (REG (bv 9223372038767359736 (bitvector 64)))	; Register: R8
                    (REG (bv 0 (bitvector 64)))	; Register: R9
                    (REG (bv 0 (bitvector 64)))	; Register: R10
                    (REG (bv 18428729677331906392 (bitvector 64)))	; Register: R11
                    (REG (bv 0 (bitvector 64)))	; Register: R12
                    (REG (bv 0 (bitvector 64)))	; Register: R13
                    (REG (bv 0 (bitvector 64)))	; Register: R14
                    (REG (bv 0 (bitvector 64)))	; Register: R15
                    (REG (bv 0 (bitvector 64)))	; Register: R16
                    (REG (bv 0 (bitvector 64)))	; Register: R17
                    (REG (bv 18014398527312032 (bitvector 64)))	; Register: R18
                    (REG (bv 0 (bitvector 64)))	; Register: R19
                    (REG (bv 0 (bitvector 64)))	; Register: R20
                    (REG (bv 0 (bitvector 64)))	; Register: R21
                    (REG (bv 0 (bitvector 64)))	; Register: R22
                    (REG (bv 0 (bitvector 64)))	; Register: R23
                    (REG (bv 0 (bitvector 64)))	; Register: R24
                    (REG (bv 0 (bitvector 64)))	; Register: R25
                    (REG (bv 0 (bitvector 64)))	; Register: R26
                    (REG (bv 0 (bitvector 64)))	; Register: R27
                    (REG (bv 9223372037091885696 (bitvector 64)))	; Register: R28
                    (REG (bv 0 (bitvector 64)))	; Register: R29
                    (REG (bv 0 (bitvector 64)))	; Register: R30
                    (REG (bv 4194336 (bitvector 64)))	; Register: ip
                    )

	                 ; Memory
                   (vector-immutable
                    )

	                 ; Instruction Address
                   (bv 4194336 (bitvector 64))

	                 ; Operands
                   (vector-immutable
                    (OPERAND (bv 0 (bitvector 64)))
                    (OPERAND (bv 0 (bitvector 64)))
                    (OPERAND (bv 0 (bitvector 64)))
                    (OPERAND (bv 0 (bitvector 64)))
                    )
))

; Instruction: and     x17, x19, x22
(define c51-r0_9 (make-run	 ; Registers
	                 (vector-immutable
                    (REG (bv 1 (bitvector 8)))	; Register: ProcState_C
                    (REG (bv 0 (bitvector 8)))	; Register: ProcState_N
                    (REG (bv 0 (bitvector 8)))	; Register: ProcState_V
                    (REG (bv 1 (bitvector 8)))	; Register: ProcState_Z
                    (REG (bv 0 (bitvector 64)))	; Register: SP_EL0
                    (REG (bv 0 (bitvector 64)))	; Register: R0
                    (REG (bv 0 (bitvector 64)))	; Register: R1
                    (REG (bv 0 (bitvector 64)))	; Register: R2
                    (REG (bv 9223372038767359736 (bitvector 64)))	; Register: R3
                    (REG (bv 0 (bitvector 64)))	; Register: R4
                    (REG (bv 0 (bitvector 64)))	; Register: R5
                    (REG (bv 0 (bitvector 64)))	; Register: R6
                    (REG (bv 0 (bitvector 64)))	; Register: R7
                    (REG (bv 9223372038767359736 (bitvector 64)))	; Register: R8
                    (REG (bv 0 (bitvector 64)))	; Register: R9
                    (REG (bv 0 (bitvector 64)))	; Register: R10
                    (REG (bv 18428729677331906392 (bitvector 64)))	; Register: R11
                    (REG (bv 0 (bitvector 64)))	; Register: R12
                    (REG (bv 0 (bitvector 64)))	; Register: R13
                    (REG (bv 0 (bitvector 64)))	; Register: R14
                    (REG (bv 0 (bitvector 64)))	; Register: R15
                    (REG (bv 0 (bitvector 64)))	; Register: R16
                    (REG (bv 0 (bitvector 64)))	; Register: R17
                    (REG (bv 18014398527312032 (bitvector 64)))	; Register: R18
                    (REG (bv 0 (bitvector 64)))	; Register: R19
                    (REG (bv 0 (bitvector 64)))	; Register: R20
                    (REG (bv 0 (bitvector 64)))	; Register: R21
                    (REG (bv 0 (bitvector 64)))	; Register: R22
                    (REG (bv 0 (bitvector 64)))	; Register: R23
                    (REG (bv 0 (bitvector 64)))	; Register: R24
                    (REG (bv 0 (bitvector 64)))	; Register: R25
                    (REG (bv 0 (bitvector 64)))	; Register: R26
                    (REG (bv 0 (bitvector 64)))	; Register: R27
                    (REG (bv 9223372037091885696 (bitvector 64)))	; Register: R28
                    (REG (bv 0 (bitvector 64)))	; Register: R29
                    (REG (bv 0 (bitvector 64)))	; Register: R30
                    (REG (bv 4194340 (bitvector 64)))	; Register: ip
                    )

	                 ; Memory
                   (vector-immutable
                    )

	                 ; Instruction Address
                   (bv 4194340 (bitvector 64))

	                 ; Operands
                   (vector-immutable
                    (OPERAND (bv 0 (bitvector 64)))
                    (OPERAND (bv 0 (bitvector 64)))
                    (OPERAND (bv 0 (bitvector 64)))
                    (OPERAND (bv 0 (bitvector 64)))
                    )
))

; Instruction: ldr     x10, [x11, x18]
(define c51-r0_10 (make-run	 ; Registers
	                  (vector-immutable
                     (REG (bv 1 (bitvector 8)))	; Register: ProcState_C
                     (REG (bv 0 (bitvector 8)))	; Register: ProcState_N
                     (REG (bv 0 (bitvector 8)))	; Register: ProcState_V
                     (REG (bv 1 (bitvector 8)))	; Register: ProcState_Z
                     (REG (bv 0 (bitvector 64)))	; Register: SP_EL0
                     (REG (bv 0 (bitvector 64)))	; Register: R0
                     (REG (bv 0 (bitvector 64)))	; Register: R1
                     (REG (bv 0 (bitvector 64)))	; Register: R2
                     (REG (bv 9223372038767359736 (bitvector 64)))	; Register: R3
                     (REG (bv 0 (bitvector 64)))	; Register: R4
                     (REG (bv 0 (bitvector 64)))	; Register: R5
                     (REG (bv 0 (bitvector 64)))	; Register: R6
                     (REG (bv 0 (bitvector 64)))	; Register: R7
                     (REG (bv 9223372038767359736 (bitvector 64)))	; Register: R8
                     (REG (bv 0 (bitvector 64)))	; Register: R9
                     (REG (bv 0 (bitvector 64)))	; Register: R10
                     (REG (bv 18428729677331906392 (bitvector 64)))	; Register: R11
                     (REG (bv 0 (bitvector 64)))	; Register: R12
                     (REG (bv 0 (bitvector 64)))	; Register: R13
                     (REG (bv 0 (bitvector 64)))	; Register: R14
                     (REG (bv 0 (bitvector 64)))	; Register: R15
                     (REG (bv 0 (bitvector 64)))	; Register: R16
                     (REG (bv 0 (bitvector 64)))	; Register: R17
                     (REG (bv 18014398527312032 (bitvector 64)))	; Register: R18
                     (REG (bv 0 (bitvector 64)))	; Register: R19
                     (REG (bv 0 (bitvector 64)))	; Register: R20
                     (REG (bv 0 (bitvector 64)))	; Register: R21
                     (REG (bv 0 (bitvector 64)))	; Register: R22
                     (REG (bv 0 (bitvector 64)))	; Register: R23
                     (REG (bv 0 (bitvector 64)))	; Register: R24
                     (REG (bv 0 (bitvector 64)))	; Register: R25
                     (REG (bv 0 (bitvector 64)))	; Register: R26
                     (REG (bv 0 (bitvector 64)))	; Register: R27
                     (REG (bv 9223372037091885696 (bitvector 64)))	; Register: R28
                     (REG (bv 0 (bitvector 64)))	; Register: R29
                     (REG (bv 0 (bitvector 64)))	; Register: R30
                     (REG (bv 4194344 (bitvector 64)))	; Register: ip
                     )

	                  ; Memory
                    (vector-immutable
                     )

	                  ; Instruction Address
                    (bv 4194344 (bitvector 64))

	                  ; Operands
                    (vector-immutable
                     (OPERAND (bv 0 (bitvector 64)))
                     (OPERAND (bv 2149666808 (bitvector 64)))
                     (OPERAND (bv 0 (bitvector 64)))
                     )
))

(define c51-r0 (list c51-r0_0 c51-r0_1 c51-r0_2 c51-r0_3 c51-r0_4 c51-r0_5 c51-r0_6 c51-r0_7 c51-r0_8 c51-r0_9 c51-r0_10))


; Instruction: add     x29, x2, x25
(define c51-r1_0 (make-run	 ; Registers
	                 (vector-immutable
                    (REG (bv 0 (bitvector 8)))	; Register: ProcState_C
                    (REG (bv 0 (bitvector 8)))	; Register: ProcState_N
                    (REG (bv 0 (bitvector 8)))	; Register: ProcState_V
                    (REG (bv 0 (bitvector 8)))	; Register: ProcState_Z
                    (REG (bv 0 (bitvector 64)))	; Register: SP_EL0
                    (REG (bv 0 (bitvector 64)))	; Register: R0
                    (REG (bv 0 (bitvector 64)))	; Register: R1
                    (REG (bv 0 (bitvector 64)))	; Register: R2
                    (REG (bv 9223372038766950264 (bitvector 64)))	; Register: R3
                    (REG (bv 0 (bitvector 64)))	; Register: R4
                    (REG (bv 0 (bitvector 64)))	; Register: R5
                    (REG (bv 0 (bitvector 64)))	; Register: R6
                    (REG (bv 0 (bitvector 64)))	; Register: R7
                    (REG (bv 0 (bitvector 64)))	; Register: R8
                    (REG (bv 0 (bitvector 64)))	; Register: R9
                    (REG (bv 0 (bitvector 64)))	; Register: R10
                    (REG (bv 8935141662830559156 (bitvector 64)))	; Register: R11
                    (REG (bv 0 (bitvector 64)))	; Register: R12
                    (REG (bv 0 (bitvector 64)))	; Register: R13
                    (REG (bv 0 (bitvector 64)))	; Register: R14
                    (REG (bv 0 (bitvector 64)))	; Register: R15
                    (REG (bv 0 (bitvector 64)))	; Register: R16
                    (REG (bv 0 (bitvector 64)))	; Register: R17
                    (REG (bv 9511602413028712484 (bitvector 64)))	; Register: R18
                    (REG (bv 0 (bitvector 64)))	; Register: R19
                    (REG (bv 0 (bitvector 64)))	; Register: R20
                    (REG (bv 0 (bitvector 64)))	; Register: R21
                    (REG (bv 0 (bitvector 64)))	; Register: R22
                    (REG (bv 0 (bitvector 64)))	; Register: R23
                    (REG (bv 0 (bitvector 64)))	; Register: R24
                    (REG (bv 0 (bitvector 64)))	; Register: R25
                    (REG (bv 0 (bitvector 64)))	; Register: R26
                    (REG (bv 0 (bitvector 64)))	; Register: R27
                    (REG (bv 9223372037092365216 (bitvector 64)))	; Register: R28
                    (REG (bv 0 (bitvector 64)))	; Register: R29
                    (REG (bv 0 (bitvector 64)))	; Register: R30
                    (REG (bv 4194304 (bitvector 64)))	; Register: ip
                    )

	                 ; Memory
                   (vector-immutable
                    )

	                 ; Instruction Address
                   (bv 4194304 (bitvector 64))

	                 ; Operands
                   (vector-immutable
                    (OPERAND (bv 0 (bitvector 64)))
                    (OPERAND (bv 0 (bitvector 64)))
                    (OPERAND (bv 0 (bitvector 64)))
                    (OPERAND (bv 0 (bitvector 64)))
                    )
))

; Instruction: and     x29, x22, x18
(define c51-r1_1 (make-run	 ; Registers
	                 (vector-immutable
                    (REG (bv 0 (bitvector 8)))	; Register: ProcState_C
                    (REG (bv 0 (bitvector 8)))	; Register: ProcState_N
                    (REG (bv 0 (bitvector 8)))	; Register: ProcState_V
                    (REG (bv 0 (bitvector 8)))	; Register: ProcState_Z
                    (REG (bv 0 (bitvector 64)))	; Register: SP_EL0
                    (REG (bv 0 (bitvector 64)))	; Register: R0
                    (REG (bv 0 (bitvector 64)))	; Register: R1
                    (REG (bv 0 (bitvector 64)))	; Register: R2
                    (REG (bv 9223372038766950264 (bitvector 64)))	; Register: R3
                    (REG (bv 0 (bitvector 64)))	; Register: R4
                    (REG (bv 0 (bitvector 64)))	; Register: R5
                    (REG (bv 0 (bitvector 64)))	; Register: R6
                    (REG (bv 0 (bitvector 64)))	; Register: R7
                    (REG (bv 0 (bitvector 64)))	; Register: R8
                    (REG (bv 0 (bitvector 64)))	; Register: R9
                    (REG (bv 0 (bitvector 64)))	; Register: R10
                    (REG (bv 8935141662830559156 (bitvector 64)))	; Register: R11
                    (REG (bv 0 (bitvector 64)))	; Register: R12
                    (REG (bv 0 (bitvector 64)))	; Register: R13
                    (REG (bv 0 (bitvector 64)))	; Register: R14
                    (REG (bv 0 (bitvector 64)))	; Register: R15
                    (REG (bv 0 (bitvector 64)))	; Register: R16
                    (REG (bv 0 (bitvector 64)))	; Register: R17
                    (REG (bv 9511602413028712484 (bitvector 64)))	; Register: R18
                    (REG (bv 0 (bitvector 64)))	; Register: R19
                    (REG (bv 0 (bitvector 64)))	; Register: R20
                    (REG (bv 0 (bitvector 64)))	; Register: R21
                    (REG (bv 0 (bitvector 64)))	; Register: R22
                    (REG (bv 0 (bitvector 64)))	; Register: R23
                    (REG (bv 0 (bitvector 64)))	; Register: R24
                    (REG (bv 0 (bitvector 64)))	; Register: R25
                    (REG (bv 0 (bitvector 64)))	; Register: R26
                    (REG (bv 0 (bitvector 64)))	; Register: R27
                    (REG (bv 9223372037092365216 (bitvector 64)))	; Register: R28
                    (REG (bv 0 (bitvector 64)))	; Register: R29
                    (REG (bv 0 (bitvector 64)))	; Register: R30
                    (REG (bv 4194308 (bitvector 64)))	; Register: ip
                    )

	                 ; Memory
                   (vector-immutable
                    )

	                 ; Instruction Address
                   (bv 4194308 (bitvector 64))

	                 ; Operands
                   (vector-immutable
                    (OPERAND (bv 0 (bitvector 64)))
                    (OPERAND (bv 9511602413028712484 (bitvector 64)))
                    (OPERAND (bv 0 (bitvector 64)))
                    (OPERAND (bv 0 (bitvector 64)))
                    )
))

; Instruction: add     x8, x3, x6
(define c51-r1_2 (make-run	 ; Registers
	                 (vector-immutable
                    (REG (bv 0 (bitvector 8)))	; Register: ProcState_C
                    (REG (bv 0 (bitvector 8)))	; Register: ProcState_N
                    (REG (bv 0 (bitvector 8)))	; Register: ProcState_V
                    (REG (bv 0 (bitvector 8)))	; Register: ProcState_Z
                    (REG (bv 0 (bitvector 64)))	; Register: SP_EL0
                    (REG (bv 0 (bitvector 64)))	; Register: R0
                    (REG (bv 0 (bitvector 64)))	; Register: R1
                    (REG (bv 0 (bitvector 64)))	; Register: R2
                    (REG (bv 9223372038766950264 (bitvector 64)))	; Register: R3
                    (REG (bv 0 (bitvector 64)))	; Register: R4
                    (REG (bv 0 (bitvector 64)))	; Register: R5
                    (REG (bv 0 (bitvector 64)))	; Register: R6
                    (REG (bv 0 (bitvector 64)))	; Register: R7
                    (REG (bv 0 (bitvector 64)))	; Register: R8
                    (REG (bv 0 (bitvector 64)))	; Register: R9
                    (REG (bv 0 (bitvector 64)))	; Register: R10
                    (REG (bv 8935141662830559156 (bitvector 64)))	; Register: R11
                    (REG (bv 0 (bitvector 64)))	; Register: R12
                    (REG (bv 0 (bitvector 64)))	; Register: R13
                    (REG (bv 0 (bitvector 64)))	; Register: R14
                    (REG (bv 0 (bitvector 64)))	; Register: R15
                    (REG (bv 0 (bitvector 64)))	; Register: R16
                    (REG (bv 0 (bitvector 64)))	; Register: R17
                    (REG (bv 9511602413028712484 (bitvector 64)))	; Register: R18
                    (REG (bv 0 (bitvector 64)))	; Register: R19
                    (REG (bv 0 (bitvector 64)))	; Register: R20
                    (REG (bv 0 (bitvector 64)))	; Register: R21
                    (REG (bv 0 (bitvector 64)))	; Register: R22
                    (REG (bv 0 (bitvector 64)))	; Register: R23
                    (REG (bv 0 (bitvector 64)))	; Register: R24
                    (REG (bv 0 (bitvector 64)))	; Register: R25
                    (REG (bv 0 (bitvector 64)))	; Register: R26
                    (REG (bv 0 (bitvector 64)))	; Register: R27
                    (REG (bv 9223372037092365216 (bitvector 64)))	; Register: R28
                    (REG (bv 0 (bitvector 64)))	; Register: R29
                    (REG (bv 0 (bitvector 64)))	; Register: R30
                    (REG (bv 4194312 (bitvector 64)))	; Register: ip
                    )

	                 ; Memory
                   (vector-immutable
                    )

	                 ; Instruction Address
                   (bv 4194312 (bitvector 64))

	                 ; Operands
                   (vector-immutable
                    (OPERAND (bv 0 (bitvector 64)))
                    (OPERAND (bv 9223372038766950264 (bitvector 64)))
                    (OPERAND (bv 0 (bitvector 64)))
                    (OPERAND (bv 9223372038766950264 (bitvector 64)))
                    )
))

; Instruction: cmp     x4, x16
(define c51-r1_3 (make-run	 ; Registers
	                 (vector-immutable
                    (REG (bv 0 (bitvector 8)))	; Register: ProcState_C
                    (REG (bv 0 (bitvector 8)))	; Register: ProcState_N
                    (REG (bv 0 (bitvector 8)))	; Register: ProcState_V
                    (REG (bv 0 (bitvector 8)))	; Register: ProcState_Z
                    (REG (bv 0 (bitvector 64)))	; Register: SP_EL0
                    (REG (bv 0 (bitvector 64)))	; Register: R0
                    (REG (bv 0 (bitvector 64)))	; Register: R1
                    (REG (bv 0 (bitvector 64)))	; Register: R2
                    (REG (bv 9223372038766950264 (bitvector 64)))	; Register: R3
                    (REG (bv 0 (bitvector 64)))	; Register: R4
                    (REG (bv 0 (bitvector 64)))	; Register: R5
                    (REG (bv 0 (bitvector 64)))	; Register: R6
                    (REG (bv 0 (bitvector 64)))	; Register: R7
                    (REG (bv 9223372038766950264 (bitvector 64)))	; Register: R8
                    (REG (bv 0 (bitvector 64)))	; Register: R9
                    (REG (bv 0 (bitvector 64)))	; Register: R10
                    (REG (bv 8935141662830559156 (bitvector 64)))	; Register: R11
                    (REG (bv 0 (bitvector 64)))	; Register: R12
                    (REG (bv 0 (bitvector 64)))	; Register: R13
                    (REG (bv 0 (bitvector 64)))	; Register: R14
                    (REG (bv 0 (bitvector 64)))	; Register: R15
                    (REG (bv 0 (bitvector 64)))	; Register: R16
                    (REG (bv 0 (bitvector 64)))	; Register: R17
                    (REG (bv 9511602413028712484 (bitvector 64)))	; Register: R18
                    (REG (bv 0 (bitvector 64)))	; Register: R19
                    (REG (bv 0 (bitvector 64)))	; Register: R20
                    (REG (bv 0 (bitvector 64)))	; Register: R21
                    (REG (bv 0 (bitvector 64)))	; Register: R22
                    (REG (bv 0 (bitvector 64)))	; Register: R23
                    (REG (bv 0 (bitvector 64)))	; Register: R24
                    (REG (bv 0 (bitvector 64)))	; Register: R25
                    (REG (bv 0 (bitvector 64)))	; Register: R26
                    (REG (bv 0 (bitvector 64)))	; Register: R27
                    (REG (bv 9223372037092365216 (bitvector 64)))	; Register: R28
                    (REG (bv 0 (bitvector 64)))	; Register: R29
                    (REG (bv 0 (bitvector 64)))	; Register: R30
                    (REG (bv 4194316 (bitvector 64)))	; Register: ip
                    )

	                 ; Memory
                   (vector-immutable
                    )

	                 ; Instruction Address
                   (bv 4194316 (bitvector 64))

	                 ; Operands
                   (vector-immutable
                    (OPERAND (bv 0 (bitvector 8)))
                    (OPERAND (bv 0 (bitvector 8)))
                    (OPERAND (bv 0 (bitvector 8)))
                    (OPERAND (bv 0 (bitvector 8)))
                    (OPERAND (bv 0 (bitvector 64)))
                    (OPERAND (bv 0 (bitvector 64)))
                    )
))

; Instruction: b.ne    #0x400014
(define c51-r1_4 (make-run	 ; Registers
	                 (vector-immutable
                    (REG (bv 1 (bitvector 8)))	; Register: ProcState_C
                    (REG (bv 0 (bitvector 8)))	; Register: ProcState_N
                    (REG (bv 0 (bitvector 8)))	; Register: ProcState_V
                    (REG (bv 1 (bitvector 8)))	; Register: ProcState_Z
                    (REG (bv 0 (bitvector 64)))	; Register: SP_EL0
                    (REG (bv 0 (bitvector 64)))	; Register: R0
                    (REG (bv 0 (bitvector 64)))	; Register: R1
                    (REG (bv 0 (bitvector 64)))	; Register: R2
                    (REG (bv 9223372038766950264 (bitvector 64)))	; Register: R3
                    (REG (bv 0 (bitvector 64)))	; Register: R4
                    (REG (bv 0 (bitvector 64)))	; Register: R5
                    (REG (bv 0 (bitvector 64)))	; Register: R6
                    (REG (bv 0 (bitvector 64)))	; Register: R7
                    (REG (bv 9223372038766950264 (bitvector 64)))	; Register: R8
                    (REG (bv 0 (bitvector 64)))	; Register: R9
                    (REG (bv 0 (bitvector 64)))	; Register: R10
                    (REG (bv 8935141662830559156 (bitvector 64)))	; Register: R11
                    (REG (bv 0 (bitvector 64)))	; Register: R12
                    (REG (bv 0 (bitvector 64)))	; Register: R13
                    (REG (bv 0 (bitvector 64)))	; Register: R14
                    (REG (bv 0 (bitvector 64)))	; Register: R15
                    (REG (bv 0 (bitvector 64)))	; Register: R16
                    (REG (bv 0 (bitvector 64)))	; Register: R17
                    (REG (bv 9511602413028712484 (bitvector 64)))	; Register: R18
                    (REG (bv 0 (bitvector 64)))	; Register: R19
                    (REG (bv 0 (bitvector 64)))	; Register: R20
                    (REG (bv 0 (bitvector 64)))	; Register: R21
                    (REG (bv 0 (bitvector 64)))	; Register: R22
                    (REG (bv 0 (bitvector 64)))	; Register: R23
                    (REG (bv 0 (bitvector 64)))	; Register: R24
                    (REG (bv 0 (bitvector 64)))	; Register: R25
                    (REG (bv 0 (bitvector 64)))	; Register: R26
                    (REG (bv 0 (bitvector 64)))	; Register: R27
                    (REG (bv 9223372037092365216 (bitvector 64)))	; Register: R28
                    (REG (bv 0 (bitvector 64)))	; Register: R29
                    (REG (bv 0 (bitvector 64)))	; Register: R30
                    (REG (bv 4194320 (bitvector 64)))	; Register: ip
                    )

	                 ; Memory
                   (vector-immutable
                    )

	                 ; Instruction Address
                   (bv 4194320 (bitvector 64))

	                 ; Operands
                   (vector-immutable
                    )
))

; Instruction: str     x0, [x28, x3]
(define c51-r1_5 (make-run	 ; Registers
	                 (vector-immutable
                    (REG (bv 1 (bitvector 8)))	; Register: ProcState_C
                    (REG (bv 0 (bitvector 8)))	; Register: ProcState_N
                    (REG (bv 0 (bitvector 8)))	; Register: ProcState_V
                    (REG (bv 1 (bitvector 8)))	; Register: ProcState_Z
                    (REG (bv 0 (bitvector 64)))	; Register: SP_EL0
                    (REG (bv 0 (bitvector 64)))	; Register: R0
                    (REG (bv 0 (bitvector 64)))	; Register: R1
                    (REG (bv 0 (bitvector 64)))	; Register: R2
                    (REG (bv 9223372038766950264 (bitvector 64)))	; Register: R3
                    (REG (bv 0 (bitvector 64)))	; Register: R4
                    (REG (bv 0 (bitvector 64)))	; Register: R5
                    (REG (bv 0 (bitvector 64)))	; Register: R6
                    (REG (bv 0 (bitvector 64)))	; Register: R7
                    (REG (bv 9223372038766950264 (bitvector 64)))	; Register: R8
                    (REG (bv 0 (bitvector 64)))	; Register: R9
                    (REG (bv 0 (bitvector 64)))	; Register: R10
                    (REG (bv 8935141662830559156 (bitvector 64)))	; Register: R11
                    (REG (bv 0 (bitvector 64)))	; Register: R12
                    (REG (bv 0 (bitvector 64)))	; Register: R13
                    (REG (bv 0 (bitvector 64)))	; Register: R14
                    (REG (bv 0 (bitvector 64)))	; Register: R15
                    (REG (bv 0 (bitvector 64)))	; Register: R16
                    (REG (bv 0 (bitvector 64)))	; Register: R17
                    (REG (bv 9511602413028712484 (bitvector 64)))	; Register: R18
                    (REG (bv 0 (bitvector 64)))	; Register: R19
                    (REG (bv 0 (bitvector 64)))	; Register: R20
                    (REG (bv 0 (bitvector 64)))	; Register: R21
                    (REG (bv 0 (bitvector 64)))	; Register: R22
                    (REG (bv 0 (bitvector 64)))	; Register: R23
                    (REG (bv 0 (bitvector 64)))	; Register: R24
                    (REG (bv 0 (bitvector 64)))	; Register: R25
                    (REG (bv 0 (bitvector 64)))	; Register: R26
                    (REG (bv 0 (bitvector 64)))	; Register: R27
                    (REG (bv 9223372037092365216 (bitvector 64)))	; Register: R28
                    (REG (bv 0 (bitvector 64)))	; Register: R29
                    (REG (bv 0 (bitvector 64)))	; Register: R30
                    (REG (bv 4194324 (bitvector 64)))	; Register: ip
                    )

	                 ; Memory
                   (vector-immutable
                    )

	                 ; Instruction Address
                   (bv 4194324 (bitvector 64))

	                 ; Operands
                   (vector-immutable
                    (OPERAND (bv 0 (bitvector 64)))
                    (OPERAND (bv 2149763864 (bitvector 64)))
                    )
))

; Instruction: nop     
(define c51-r1_6 (make-run	 ; Registers
	                 (vector-immutable
                    (REG (bv 1 (bitvector 8)))	; Register: ProcState_C
                    (REG (bv 0 (bitvector 8)))	; Register: ProcState_N
                    (REG (bv 0 (bitvector 8)))	; Register: ProcState_V
                    (REG (bv 1 (bitvector 8)))	; Register: ProcState_Z
                    (REG (bv 0 (bitvector 64)))	; Register: SP_EL0
                    (REG (bv 0 (bitvector 64)))	; Register: R0
                    (REG (bv 0 (bitvector 64)))	; Register: R1
                    (REG (bv 0 (bitvector 64)))	; Register: R2
                    (REG (bv 9223372038766950264 (bitvector 64)))	; Register: R3
                    (REG (bv 0 (bitvector 64)))	; Register: R4
                    (REG (bv 0 (bitvector 64)))	; Register: R5
                    (REG (bv 0 (bitvector 64)))	; Register: R6
                    (REG (bv 0 (bitvector 64)))	; Register: R7
                    (REG (bv 9223372038766950264 (bitvector 64)))	; Register: R8
                    (REG (bv 0 (bitvector 64)))	; Register: R9
                    (REG (bv 0 (bitvector 64)))	; Register: R10
                    (REG (bv 8935141662830559156 (bitvector 64)))	; Register: R11
                    (REG (bv 0 (bitvector 64)))	; Register: R12
                    (REG (bv 0 (bitvector 64)))	; Register: R13
                    (REG (bv 0 (bitvector 64)))	; Register: R14
                    (REG (bv 0 (bitvector 64)))	; Register: R15
                    (REG (bv 0 (bitvector 64)))	; Register: R16
                    (REG (bv 0 (bitvector 64)))	; Register: R17
                    (REG (bv 9511602413028712484 (bitvector 64)))	; Register: R18
                    (REG (bv 0 (bitvector 64)))	; Register: R19
                    (REG (bv 0 (bitvector 64)))	; Register: R20
                    (REG (bv 0 (bitvector 64)))	; Register: R21
                    (REG (bv 0 (bitvector 64)))	; Register: R22
                    (REG (bv 0 (bitvector 64)))	; Register: R23
                    (REG (bv 0 (bitvector 64)))	; Register: R24
                    (REG (bv 0 (bitvector 64)))	; Register: R25
                    (REG (bv 0 (bitvector 64)))	; Register: R26
                    (REG (bv 0 (bitvector 64)))	; Register: R27
                    (REG (bv 9223372037092365216 (bitvector 64)))	; Register: R28
                    (REG (bv 0 (bitvector 64)))	; Register: R29
                    (REG (bv 0 (bitvector 64)))	; Register: R30
                    (REG (bv 4194328 (bitvector 64)))	; Register: ip
                    )

	                 ; Memory
                   (vector-immutable
                    )

	                 ; Instruction Address
                   (bv 4194328 (bitvector 64))

	                 ; Operands
                   (vector-immutable
                    )
))

; Instruction: sub     x12, x22, x0
(define c51-r1_7 (make-run	 ; Registers
	                 (vector-immutable
                    (REG (bv 1 (bitvector 8)))	; Register: ProcState_C
                    (REG (bv 0 (bitvector 8)))	; Register: ProcState_N
                    (REG (bv 0 (bitvector 8)))	; Register: ProcState_V
                    (REG (bv 1 (bitvector 8)))	; Register: ProcState_Z
                    (REG (bv 0 (bitvector 64)))	; Register: SP_EL0
                    (REG (bv 0 (bitvector 64)))	; Register: R0
                    (REG (bv 0 (bitvector 64)))	; Register: R1
                    (REG (bv 0 (bitvector 64)))	; Register: R2
                    (REG (bv 9223372038766950264 (bitvector 64)))	; Register: R3
                    (REG (bv 0 (bitvector 64)))	; Register: R4
                    (REG (bv 0 (bitvector 64)))	; Register: R5
                    (REG (bv 0 (bitvector 64)))	; Register: R6
                    (REG (bv 0 (bitvector 64)))	; Register: R7
                    (REG (bv 9223372038766950264 (bitvector 64)))	; Register: R8
                    (REG (bv 0 (bitvector 64)))	; Register: R9
                    (REG (bv 0 (bitvector 64)))	; Register: R10
                    (REG (bv 8935141662830559156 (bitvector 64)))	; Register: R11
                    (REG (bv 0 (bitvector 64)))	; Register: R12
                    (REG (bv 0 (bitvector 64)))	; Register: R13
                    (REG (bv 0 (bitvector 64)))	; Register: R14
                    (REG (bv 0 (bitvector 64)))	; Register: R15
                    (REG (bv 0 (bitvector 64)))	; Register: R16
                    (REG (bv 0 (bitvector 64)))	; Register: R17
                    (REG (bv 9511602413028712484 (bitvector 64)))	; Register: R18
                    (REG (bv 0 (bitvector 64)))	; Register: R19
                    (REG (bv 0 (bitvector 64)))	; Register: R20
                    (REG (bv 0 (bitvector 64)))	; Register: R21
                    (REG (bv 0 (bitvector 64)))	; Register: R22
                    (REG (bv 0 (bitvector 64)))	; Register: R23
                    (REG (bv 0 (bitvector 64)))	; Register: R24
                    (REG (bv 0 (bitvector 64)))	; Register: R25
                    (REG (bv 0 (bitvector 64)))	; Register: R26
                    (REG (bv 0 (bitvector 64)))	; Register: R27
                    (REG (bv 9223372037092365216 (bitvector 64)))	; Register: R28
                    (REG (bv 0 (bitvector 64)))	; Register: R29
                    (REG (bv 0 (bitvector 64)))	; Register: R30
                    (REG (bv 4194332 (bitvector 64)))	; Register: ip
                    )

	                 ; Memory
                   (vector-immutable
                    )

	                 ; Instruction Address
                   (bv 4194332 (bitvector 64))

	                 ; Operands
                   (vector-immutable
                    (OPERAND (bv 0 (bitvector 64)))
                    (OPERAND (bv 0 (bitvector 64)))
                    (OPERAND (bv 0 (bitvector 64)))
                    (OPERAND (bv 0 (bitvector 64)))
                    )
))

; Instruction: and     x25, x0, x14
(define c51-r1_8 (make-run	 ; Registers
	                 (vector-immutable
                    (REG (bv 1 (bitvector 8)))	; Register: ProcState_C
                    (REG (bv 0 (bitvector 8)))	; Register: ProcState_N
                    (REG (bv 0 (bitvector 8)))	; Register: ProcState_V
                    (REG (bv 1 (bitvector 8)))	; Register: ProcState_Z
                    (REG (bv 0 (bitvector 64)))	; Register: SP_EL0
                    (REG (bv 0 (bitvector 64)))	; Register: R0
                    (REG (bv 0 (bitvector 64)))	; Register: R1
                    (REG (bv 0 (bitvector 64)))	; Register: R2
                    (REG (bv 9223372038766950264 (bitvector 64)))	; Register: R3
                    (REG (bv 0 (bitvector 64)))	; Register: R4
                    (REG (bv 0 (bitvector 64)))	; Register: R5
                    (REG (bv 0 (bitvector 64)))	; Register: R6
                    (REG (bv 0 (bitvector 64)))	; Register: R7
                    (REG (bv 9223372038766950264 (bitvector 64)))	; Register: R8
                    (REG (bv 0 (bitvector 64)))	; Register: R9
                    (REG (bv 0 (bitvector 64)))	; Register: R10
                    (REG (bv 8935141662830559156 (bitvector 64)))	; Register: R11
                    (REG (bv 0 (bitvector 64)))	; Register: R12
                    (REG (bv 0 (bitvector 64)))	; Register: R13
                    (REG (bv 0 (bitvector 64)))	; Register: R14
                    (REG (bv 0 (bitvector 64)))	; Register: R15
                    (REG (bv 0 (bitvector 64)))	; Register: R16
                    (REG (bv 0 (bitvector 64)))	; Register: R17
                    (REG (bv 9511602413028712484 (bitvector 64)))	; Register: R18
                    (REG (bv 0 (bitvector 64)))	; Register: R19
                    (REG (bv 0 (bitvector 64)))	; Register: R20
                    (REG (bv 0 (bitvector 64)))	; Register: R21
                    (REG (bv 0 (bitvector 64)))	; Register: R22
                    (REG (bv 0 (bitvector 64)))	; Register: R23
                    (REG (bv 0 (bitvector 64)))	; Register: R24
                    (REG (bv 0 (bitvector 64)))	; Register: R25
                    (REG (bv 0 (bitvector 64)))	; Register: R26
                    (REG (bv 0 (bitvector 64)))	; Register: R27
                    (REG (bv 9223372037092365216 (bitvector 64)))	; Register: R28
                    (REG (bv 0 (bitvector 64)))	; Register: R29
                    (REG (bv 0 (bitvector 64)))	; Register: R30
                    (REG (bv 4194336 (bitvector 64)))	; Register: ip
                    )

	                 ; Memory
                   (vector-immutable
                    )

	                 ; Instruction Address
                   (bv 4194336 (bitvector 64))

	                 ; Operands
                   (vector-immutable
                    (OPERAND (bv 0 (bitvector 64)))
                    (OPERAND (bv 0 (bitvector 64)))
                    (OPERAND (bv 0 (bitvector 64)))
                    (OPERAND (bv 0 (bitvector 64)))
                    )
))

; Instruction: and     x17, x19, x22
(define c51-r1_9 (make-run	 ; Registers
	                 (vector-immutable
                    (REG (bv 1 (bitvector 8)))	; Register: ProcState_C
                    (REG (bv 0 (bitvector 8)))	; Register: ProcState_N
                    (REG (bv 0 (bitvector 8)))	; Register: ProcState_V
                    (REG (bv 1 (bitvector 8)))	; Register: ProcState_Z
                    (REG (bv 0 (bitvector 64)))	; Register: SP_EL0
                    (REG (bv 0 (bitvector 64)))	; Register: R0
                    (REG (bv 0 (bitvector 64)))	; Register: R1
                    (REG (bv 0 (bitvector 64)))	; Register: R2
                    (REG (bv 9223372038766950264 (bitvector 64)))	; Register: R3
                    (REG (bv 0 (bitvector 64)))	; Register: R4
                    (REG (bv 0 (bitvector 64)))	; Register: R5
                    (REG (bv 0 (bitvector 64)))	; Register: R6
                    (REG (bv 0 (bitvector 64)))	; Register: R7
                    (REG (bv 9223372038766950264 (bitvector 64)))	; Register: R8
                    (REG (bv 0 (bitvector 64)))	; Register: R9
                    (REG (bv 0 (bitvector 64)))	; Register: R10
                    (REG (bv 8935141662830559156 (bitvector 64)))	; Register: R11
                    (REG (bv 0 (bitvector 64)))	; Register: R12
                    (REG (bv 0 (bitvector 64)))	; Register: R13
                    (REG (bv 0 (bitvector 64)))	; Register: R14
                    (REG (bv 0 (bitvector 64)))	; Register: R15
                    (REG (bv 0 (bitvector 64)))	; Register: R16
                    (REG (bv 0 (bitvector 64)))	; Register: R17
                    (REG (bv 9511602413028712484 (bitvector 64)))	; Register: R18
                    (REG (bv 0 (bitvector 64)))	; Register: R19
                    (REG (bv 0 (bitvector 64)))	; Register: R20
                    (REG (bv 0 (bitvector 64)))	; Register: R21
                    (REG (bv 0 (bitvector 64)))	; Register: R22
                    (REG (bv 0 (bitvector 64)))	; Register: R23
                    (REG (bv 0 (bitvector 64)))	; Register: R24
                    (REG (bv 0 (bitvector 64)))	; Register: R25
                    (REG (bv 0 (bitvector 64)))	; Register: R26
                    (REG (bv 0 (bitvector 64)))	; Register: R27
                    (REG (bv 9223372037092365216 (bitvector 64)))	; Register: R28
                    (REG (bv 0 (bitvector 64)))	; Register: R29
                    (REG (bv 0 (bitvector 64)))	; Register: R30
                    (REG (bv 4194340 (bitvector 64)))	; Register: ip
                    )

	                 ; Memory
                   (vector-immutable
                    )

	                 ; Instruction Address
                   (bv 4194340 (bitvector 64))

	                 ; Operands
                   (vector-immutable
                    (OPERAND (bv 0 (bitvector 64)))
                    (OPERAND (bv 0 (bitvector 64)))
                    (OPERAND (bv 0 (bitvector 64)))
                    (OPERAND (bv 0 (bitvector 64)))
                    )
))

; Instruction: ldr     x10, [x11, x18]
(define c51-r1_10 (make-run	 ; Registers
	                  (vector-immutable
                     (REG (bv 1 (bitvector 8)))	; Register: ProcState_C
                     (REG (bv 0 (bitvector 8)))	; Register: ProcState_N
                     (REG (bv 0 (bitvector 8)))	; Register: ProcState_V
                     (REG (bv 1 (bitvector 8)))	; Register: ProcState_Z
                     (REG (bv 0 (bitvector 64)))	; Register: SP_EL0
                     (REG (bv 0 (bitvector 64)))	; Register: R0
                     (REG (bv 0 (bitvector 64)))	; Register: R1
                     (REG (bv 0 (bitvector 64)))	; Register: R2
                     (REG (bv 9223372038766950264 (bitvector 64)))	; Register: R3
                     (REG (bv 0 (bitvector 64)))	; Register: R4
                     (REG (bv 0 (bitvector 64)))	; Register: R5
                     (REG (bv 0 (bitvector 64)))	; Register: R6
                     (REG (bv 0 (bitvector 64)))	; Register: R7
                     (REG (bv 9223372038766950264 (bitvector 64)))	; Register: R8
                     (REG (bv 0 (bitvector 64)))	; Register: R9
                     (REG (bv 0 (bitvector 64)))	; Register: R10
                     (REG (bv 8935141662830559156 (bitvector 64)))	; Register: R11
                     (REG (bv 0 (bitvector 64)))	; Register: R12
                     (REG (bv 0 (bitvector 64)))	; Register: R13
                     (REG (bv 0 (bitvector 64)))	; Register: R14
                     (REG (bv 0 (bitvector 64)))	; Register: R15
                     (REG (bv 0 (bitvector 64)))	; Register: R16
                     (REG (bv 0 (bitvector 64)))	; Register: R17
                     (REG (bv 9511602413028712484 (bitvector 64)))	; Register: R18
                     (REG (bv 0 (bitvector 64)))	; Register: R19
                     (REG (bv 0 (bitvector 64)))	; Register: R20
                     (REG (bv 0 (bitvector 64)))	; Register: R21
                     (REG (bv 0 (bitvector 64)))	; Register: R22
                     (REG (bv 0 (bitvector 64)))	; Register: R23
                     (REG (bv 0 (bitvector 64)))	; Register: R24
                     (REG (bv 0 (bitvector 64)))	; Register: R25
                     (REG (bv 0 (bitvector 64)))	; Register: R26
                     (REG (bv 0 (bitvector 64)))	; Register: R27
                     (REG (bv 9223372037092365216 (bitvector 64)))	; Register: R28
                     (REG (bv 0 (bitvector 64)))	; Register: R29
                     (REG (bv 0 (bitvector 64)))	; Register: R30
                     (REG (bv 4194344 (bitvector 64)))	; Register: ip
                     )

	                  ; Memory
                    (vector-immutable
                     )

	                  ; Instruction Address
                    (bv 4194344 (bitvector 64))

	                  ; Operands
                    (vector-immutable
                     (OPERAND (bv 0 (bitvector 64)))
                     (OPERAND (bv 2149720024 (bitvector 64)))
                     (OPERAND (bv 0 (bitvector 64)))
                     )
))

(define c51-r1 (list c51-r1_0 c51-r1_1 c51-r1_2 c51-r1_3 c51-r1_4 c51-r1_5 c51-r1_6 c51-r1_7 c51-r1_8 c51-r1_9 c51-r1_10))



; Instruction: add     x29, x2, x25
(define c52-r0_0 (make-run	 ; Registers
	                 (vector-immutable
                    (REG (bv 0 (bitvector 8)))	; Register: ProcState_C
                    (REG (bv 0 (bitvector 8)))	; Register: ProcState_N
                    (REG (bv 0 (bitvector 8)))	; Register: ProcState_V
                    (REG (bv 0 (bitvector 8)))	; Register: ProcState_Z
                    (REG (bv 0 (bitvector 64)))	; Register: SP_EL0
                    (REG (bv 0 (bitvector 64)))	; Register: R0
                    (REG (bv 0 (bitvector 64)))	; Register: R1
                    (REG (bv 0 (bitvector 64)))	; Register: R2
                    (REG (bv 17293822570174939062 (bitvector 64)))	; Register: R3
                    (REG (bv 0 (bitvector 64)))	; Register: R4
                    (REG (bv 0 (bitvector 64)))	; Register: R5
                    (REG (bv 0 (bitvector 64)))	; Register: R6
                    (REG (bv 0 (bitvector 64)))	; Register: R7
                    (REG (bv 0 (bitvector 64)))	; Register: R8
                    (REG (bv 0 (bitvector 64)))	; Register: R9
                    (REG (bv 0 (bitvector 64)))	; Register: R10
                    (REG (bv 13521422209107686571 (bitvector 64)))	; Register: R11
                    (REG (bv 0 (bitvector 64)))	; Register: R12
                    (REG (bv 0 (bitvector 64)))	; Register: R13
                    (REG (bv 0 (bitvector 64)))	; Register: R14
                    (REG (bv 0 (bitvector 64)))	; Register: R15
                    (REG (bv 0 (bitvector 64)))	; Register: R16
                    (REG (bv 0 (bitvector 64)))	; Register: R17
                    (REG (bv 4925321866751609093 (bitvector 64)))	; Register: R18
                    (REG (bv 0 (bitvector 64)))	; Register: R19
                    (REG (bv 0 (bitvector 64)))	; Register: R20
                    (REG (bv 0 (bitvector 64)))	; Register: R21
                    (REG (bv 0 (bitvector 64)))	; Register: R22
                    (REG (bv 0 (bitvector 64)))	; Register: R23
                    (REG (bv 0 (bitvector 64)))	; Register: R24
                    (REG (bv 0 (bitvector 64)))	; Register: R25
                    (REG (bv 0 (bitvector 64)))	; Register: R26
                    (REG (bv 0 (bitvector 64)))	; Register: R27
                    (REG (bv 1152921505684312122 (bitvector 64)))	; Register: R28
                    (REG (bv 0 (bitvector 64)))	; Register: R29
                    (REG (bv 0 (bitvector 64)))	; Register: R30
                    (REG (bv 4194304 (bitvector 64)))	; Register: ip
                    )

	                 ; Memory
                   (vector-immutable
                    )

	                 ; Instruction Address
                   (bv 4194304 (bitvector 64))

	                 ; Operands
                   (vector-immutable
                    (OPERAND (bv 0 (bitvector 64)))
                    (OPERAND (bv 0 (bitvector 64)))
                    (OPERAND (bv 0 (bitvector 64)))
                    (OPERAND (bv 0 (bitvector 64)))
                    )
))

; Instruction: and     x29, x22, x18
(define c52-r0_1 (make-run	 ; Registers
	                 (vector-immutable
                    (REG (bv 0 (bitvector 8)))	; Register: ProcState_C
                    (REG (bv 0 (bitvector 8)))	; Register: ProcState_N
                    (REG (bv 0 (bitvector 8)))	; Register: ProcState_V
                    (REG (bv 0 (bitvector 8)))	; Register: ProcState_Z
                    (REG (bv 0 (bitvector 64)))	; Register: SP_EL0
                    (REG (bv 0 (bitvector 64)))	; Register: R0
                    (REG (bv 0 (bitvector 64)))	; Register: R1
                    (REG (bv 0 (bitvector 64)))	; Register: R2
                    (REG (bv 17293822570174939062 (bitvector 64)))	; Register: R3
                    (REG (bv 0 (bitvector 64)))	; Register: R4
                    (REG (bv 0 (bitvector 64)))	; Register: R5
                    (REG (bv 0 (bitvector 64)))	; Register: R6
                    (REG (bv 0 (bitvector 64)))	; Register: R7
                    (REG (bv 0 (bitvector 64)))	; Register: R8
                    (REG (bv 0 (bitvector 64)))	; Register: R9
                    (REG (bv 0 (bitvector 64)))	; Register: R10
                    (REG (bv 13521422209107686571 (bitvector 64)))	; Register: R11
                    (REG (bv 0 (bitvector 64)))	; Register: R12
                    (REG (bv 0 (bitvector 64)))	; Register: R13
                    (REG (bv 0 (bitvector 64)))	; Register: R14
                    (REG (bv 0 (bitvector 64)))	; Register: R15
                    (REG (bv 0 (bitvector 64)))	; Register: R16
                    (REG (bv 0 (bitvector 64)))	; Register: R17
                    (REG (bv 4925321866751609093 (bitvector 64)))	; Register: R18
                    (REG (bv 0 (bitvector 64)))	; Register: R19
                    (REG (bv 0 (bitvector 64)))	; Register: R20
                    (REG (bv 0 (bitvector 64)))	; Register: R21
                    (REG (bv 0 (bitvector 64)))	; Register: R22
                    (REG (bv 0 (bitvector 64)))	; Register: R23
                    (REG (bv 0 (bitvector 64)))	; Register: R24
                    (REG (bv 0 (bitvector 64)))	; Register: R25
                    (REG (bv 0 (bitvector 64)))	; Register: R26
                    (REG (bv 0 (bitvector 64)))	; Register: R27
                    (REG (bv 1152921505684312122 (bitvector 64)))	; Register: R28
                    (REG (bv 0 (bitvector 64)))	; Register: R29
                    (REG (bv 0 (bitvector 64)))	; Register: R30
                    (REG (bv 4194308 (bitvector 64)))	; Register: ip
                    )

	                 ; Memory
                   (vector-immutable
                    )

	                 ; Instruction Address
                   (bv 4194308 (bitvector 64))

	                 ; Operands
                   (vector-immutable
                    (OPERAND (bv 0 (bitvector 64)))
                    (OPERAND (bv 4925321866751609093 (bitvector 64)))
                    (OPERAND (bv 0 (bitvector 64)))
                    (OPERAND (bv 0 (bitvector 64)))
                    )
))

; Instruction: add     x8, x3, x6
(define c52-r0_2 (make-run	 ; Registers
	                 (vector-immutable
                    (REG (bv 0 (bitvector 8)))	; Register: ProcState_C
                    (REG (bv 0 (bitvector 8)))	; Register: ProcState_N
                    (REG (bv 0 (bitvector 8)))	; Register: ProcState_V
                    (REG (bv 0 (bitvector 8)))	; Register: ProcState_Z
                    (REG (bv 0 (bitvector 64)))	; Register: SP_EL0
                    (REG (bv 0 (bitvector 64)))	; Register: R0
                    (REG (bv 0 (bitvector 64)))	; Register: R1
                    (REG (bv 0 (bitvector 64)))	; Register: R2
                    (REG (bv 17293822570174939062 (bitvector 64)))	; Register: R3
                    (REG (bv 0 (bitvector 64)))	; Register: R4
                    (REG (bv 0 (bitvector 64)))	; Register: R5
                    (REG (bv 0 (bitvector 64)))	; Register: R6
                    (REG (bv 0 (bitvector 64)))	; Register: R7
                    (REG (bv 0 (bitvector 64)))	; Register: R8
                    (REG (bv 0 (bitvector 64)))	; Register: R9
                    (REG (bv 0 (bitvector 64)))	; Register: R10
                    (REG (bv 13521422209107686571 (bitvector 64)))	; Register: R11
                    (REG (bv 0 (bitvector 64)))	; Register: R12
                    (REG (bv 0 (bitvector 64)))	; Register: R13
                    (REG (bv 0 (bitvector 64)))	; Register: R14
                    (REG (bv 0 (bitvector 64)))	; Register: R15
                    (REG (bv 0 (bitvector 64)))	; Register: R16
                    (REG (bv 0 (bitvector 64)))	; Register: R17
                    (REG (bv 4925321866751609093 (bitvector 64)))	; Register: R18
                    (REG (bv 0 (bitvector 64)))	; Register: R19
                    (REG (bv 0 (bitvector 64)))	; Register: R20
                    (REG (bv 0 (bitvector 64)))	; Register: R21
                    (REG (bv 0 (bitvector 64)))	; Register: R22
                    (REG (bv 0 (bitvector 64)))	; Register: R23
                    (REG (bv 0 (bitvector 64)))	; Register: R24
                    (REG (bv 0 (bitvector 64)))	; Register: R25
                    (REG (bv 0 (bitvector 64)))	; Register: R26
                    (REG (bv 0 (bitvector 64)))	; Register: R27
                    (REG (bv 1152921505684312122 (bitvector 64)))	; Register: R28
                    (REG (bv 0 (bitvector 64)))	; Register: R29
                    (REG (bv 0 (bitvector 64)))	; Register: R30
                    (REG (bv 4194312 (bitvector 64)))	; Register: ip
                    )

	                 ; Memory
                   (vector-immutable
                    )

	                 ; Instruction Address
                   (bv 4194312 (bitvector 64))

	                 ; Operands
                   (vector-immutable
                    (OPERAND (bv 0 (bitvector 64)))
                    (OPERAND (bv 17293822570174939062 (bitvector 64)))
                    (OPERAND (bv 0 (bitvector 64)))
                    (OPERAND (bv 17293822570174939062 (bitvector 64)))
                    )
))

; Instruction: cmp     x4, x16
(define c52-r0_3 (make-run	 ; Registers
	                 (vector-immutable
                    (REG (bv 0 (bitvector 8)))	; Register: ProcState_C
                    (REG (bv 0 (bitvector 8)))	; Register: ProcState_N
                    (REG (bv 0 (bitvector 8)))	; Register: ProcState_V
                    (REG (bv 0 (bitvector 8)))	; Register: ProcState_Z
                    (REG (bv 0 (bitvector 64)))	; Register: SP_EL0
                    (REG (bv 0 (bitvector 64)))	; Register: R0
                    (REG (bv 0 (bitvector 64)))	; Register: R1
                    (REG (bv 0 (bitvector 64)))	; Register: R2
                    (REG (bv 17293822570174939062 (bitvector 64)))	; Register: R3
                    (REG (bv 0 (bitvector 64)))	; Register: R4
                    (REG (bv 0 (bitvector 64)))	; Register: R5
                    (REG (bv 0 (bitvector 64)))	; Register: R6
                    (REG (bv 0 (bitvector 64)))	; Register: R7
                    (REG (bv 17293822570174939062 (bitvector 64)))	; Register: R8
                    (REG (bv 0 (bitvector 64)))	; Register: R9
                    (REG (bv 0 (bitvector 64)))	; Register: R10
                    (REG (bv 13521422209107686571 (bitvector 64)))	; Register: R11
                    (REG (bv 0 (bitvector 64)))	; Register: R12
                    (REG (bv 0 (bitvector 64)))	; Register: R13
                    (REG (bv 0 (bitvector 64)))	; Register: R14
                    (REG (bv 0 (bitvector 64)))	; Register: R15
                    (REG (bv 0 (bitvector 64)))	; Register: R16
                    (REG (bv 0 (bitvector 64)))	; Register: R17
                    (REG (bv 4925321866751609093 (bitvector 64)))	; Register: R18
                    (REG (bv 0 (bitvector 64)))	; Register: R19
                    (REG (bv 0 (bitvector 64)))	; Register: R20
                    (REG (bv 0 (bitvector 64)))	; Register: R21
                    (REG (bv 0 (bitvector 64)))	; Register: R22
                    (REG (bv 0 (bitvector 64)))	; Register: R23
                    (REG (bv 0 (bitvector 64)))	; Register: R24
                    (REG (bv 0 (bitvector 64)))	; Register: R25
                    (REG (bv 0 (bitvector 64)))	; Register: R26
                    (REG (bv 0 (bitvector 64)))	; Register: R27
                    (REG (bv 1152921505684312122 (bitvector 64)))	; Register: R28
                    (REG (bv 0 (bitvector 64)))	; Register: R29
                    (REG (bv 0 (bitvector 64)))	; Register: R30
                    (REG (bv 4194316 (bitvector 64)))	; Register: ip
                    )

	                 ; Memory
                   (vector-immutable
                    )

	                 ; Instruction Address
                   (bv 4194316 (bitvector 64))

	                 ; Operands
                   (vector-immutable
                    (OPERAND (bv 0 (bitvector 8)))
                    (OPERAND (bv 0 (bitvector 8)))
                    (OPERAND (bv 0 (bitvector 8)))
                    (OPERAND (bv 0 (bitvector 8)))
                    (OPERAND (bv 0 (bitvector 64)))
                    (OPERAND (bv 0 (bitvector 64)))
                    )
))

; Instruction: b.ne    #0x400014
(define c52-r0_4 (make-run	 ; Registers
	                 (vector-immutable
                    (REG (bv 1 (bitvector 8)))	; Register: ProcState_C
                    (REG (bv 0 (bitvector 8)))	; Register: ProcState_N
                    (REG (bv 0 (bitvector 8)))	; Register: ProcState_V
                    (REG (bv 1 (bitvector 8)))	; Register: ProcState_Z
                    (REG (bv 0 (bitvector 64)))	; Register: SP_EL0
                    (REG (bv 0 (bitvector 64)))	; Register: R0
                    (REG (bv 0 (bitvector 64)))	; Register: R1
                    (REG (bv 0 (bitvector 64)))	; Register: R2
                    (REG (bv 17293822570174939062 (bitvector 64)))	; Register: R3
                    (REG (bv 0 (bitvector 64)))	; Register: R4
                    (REG (bv 0 (bitvector 64)))	; Register: R5
                    (REG (bv 0 (bitvector 64)))	; Register: R6
                    (REG (bv 0 (bitvector 64)))	; Register: R7
                    (REG (bv 17293822570174939062 (bitvector 64)))	; Register: R8
                    (REG (bv 0 (bitvector 64)))	; Register: R9
                    (REG (bv 0 (bitvector 64)))	; Register: R10
                    (REG (bv 13521422209107686571 (bitvector 64)))	; Register: R11
                    (REG (bv 0 (bitvector 64)))	; Register: R12
                    (REG (bv 0 (bitvector 64)))	; Register: R13
                    (REG (bv 0 (bitvector 64)))	; Register: R14
                    (REG (bv 0 (bitvector 64)))	; Register: R15
                    (REG (bv 0 (bitvector 64)))	; Register: R16
                    (REG (bv 0 (bitvector 64)))	; Register: R17
                    (REG (bv 4925321866751609093 (bitvector 64)))	; Register: R18
                    (REG (bv 0 (bitvector 64)))	; Register: R19
                    (REG (bv 0 (bitvector 64)))	; Register: R20
                    (REG (bv 0 (bitvector 64)))	; Register: R21
                    (REG (bv 0 (bitvector 64)))	; Register: R22
                    (REG (bv 0 (bitvector 64)))	; Register: R23
                    (REG (bv 0 (bitvector 64)))	; Register: R24
                    (REG (bv 0 (bitvector 64)))	; Register: R25
                    (REG (bv 0 (bitvector 64)))	; Register: R26
                    (REG (bv 0 (bitvector 64)))	; Register: R27
                    (REG (bv 1152921505684312122 (bitvector 64)))	; Register: R28
                    (REG (bv 0 (bitvector 64)))	; Register: R29
                    (REG (bv 0 (bitvector 64)))	; Register: R30
                    (REG (bv 4194320 (bitvector 64)))	; Register: ip
                    )

	                 ; Memory
                   (vector-immutable
                    )

	                 ; Instruction Address
                   (bv 4194320 (bitvector 64))

	                 ; Operands
                   (vector-immutable
                    )
))

; Instruction: str     x0, [x28, x3]
(define c52-r0_5 (make-run	 ; Registers
	                 (vector-immutable
                    (REG (bv 1 (bitvector 8)))	; Register: ProcState_C
                    (REG (bv 0 (bitvector 8)))	; Register: ProcState_N
                    (REG (bv 0 (bitvector 8)))	; Register: ProcState_V
                    (REG (bv 1 (bitvector 8)))	; Register: ProcState_Z
                    (REG (bv 0 (bitvector 64)))	; Register: SP_EL0
                    (REG (bv 0 (bitvector 64)))	; Register: R0
                    (REG (bv 0 (bitvector 64)))	; Register: R1
                    (REG (bv 0 (bitvector 64)))	; Register: R2
                    (REG (bv 17293822570174939062 (bitvector 64)))	; Register: R3
                    (REG (bv 0 (bitvector 64)))	; Register: R4
                    (REG (bv 0 (bitvector 64)))	; Register: R5
                    (REG (bv 0 (bitvector 64)))	; Register: R6
                    (REG (bv 0 (bitvector 64)))	; Register: R7
                    (REG (bv 17293822570174939062 (bitvector 64)))	; Register: R8
                    (REG (bv 0 (bitvector 64)))	; Register: R9
                    (REG (bv 0 (bitvector 64)))	; Register: R10
                    (REG (bv 13521422209107686571 (bitvector 64)))	; Register: R11
                    (REG (bv 0 (bitvector 64)))	; Register: R12
                    (REG (bv 0 (bitvector 64)))	; Register: R13
                    (REG (bv 0 (bitvector 64)))	; Register: R14
                    (REG (bv 0 (bitvector 64)))	; Register: R15
                    (REG (bv 0 (bitvector 64)))	; Register: R16
                    (REG (bv 0 (bitvector 64)))	; Register: R17
                    (REG (bv 4925321866751609093 (bitvector 64)))	; Register: R18
                    (REG (bv 0 (bitvector 64)))	; Register: R19
                    (REG (bv 0 (bitvector 64)))	; Register: R20
                    (REG (bv 0 (bitvector 64)))	; Register: R21
                    (REG (bv 0 (bitvector 64)))	; Register: R22
                    (REG (bv 0 (bitvector 64)))	; Register: R23
                    (REG (bv 0 (bitvector 64)))	; Register: R24
                    (REG (bv 0 (bitvector 64)))	; Register: R25
                    (REG (bv 0 (bitvector 64)))	; Register: R26
                    (REG (bv 0 (bitvector 64)))	; Register: R27
                    (REG (bv 1152921505684312122 (bitvector 64)))	; Register: R28
                    (REG (bv 0 (bitvector 64)))	; Register: R29
                    (REG (bv 0 (bitvector 64)))	; Register: R30
                    (REG (bv 4194324 (bitvector 64)))	; Register: ip
                    )

	                 ; Memory
                   (vector-immutable
                    )

	                 ; Instruction Address
                   (bv 4194324 (bitvector 64))

	                 ; Operands
                   (vector-immutable
                    (OPERAND (bv 0 (bitvector 64)))
                    (OPERAND (bv 2149699568 (bitvector 64)))
                    )
))

; Instruction: nop     
(define c52-r0_6 (make-run	 ; Registers
	                 (vector-immutable
                    (REG (bv 1 (bitvector 8)))	; Register: ProcState_C
                    (REG (bv 0 (bitvector 8)))	; Register: ProcState_N
                    (REG (bv 0 (bitvector 8)))	; Register: ProcState_V
                    (REG (bv 1 (bitvector 8)))	; Register: ProcState_Z
                    (REG (bv 0 (bitvector 64)))	; Register: SP_EL0
                    (REG (bv 0 (bitvector 64)))	; Register: R0
                    (REG (bv 0 (bitvector 64)))	; Register: R1
                    (REG (bv 0 (bitvector 64)))	; Register: R2
                    (REG (bv 17293822570174939062 (bitvector 64)))	; Register: R3
                    (REG (bv 0 (bitvector 64)))	; Register: R4
                    (REG (bv 0 (bitvector 64)))	; Register: R5
                    (REG (bv 0 (bitvector 64)))	; Register: R6
                    (REG (bv 0 (bitvector 64)))	; Register: R7
                    (REG (bv 17293822570174939062 (bitvector 64)))	; Register: R8
                    (REG (bv 0 (bitvector 64)))	; Register: R9
                    (REG (bv 0 (bitvector 64)))	; Register: R10
                    (REG (bv 13521422209107686571 (bitvector 64)))	; Register: R11
                    (REG (bv 0 (bitvector 64)))	; Register: R12
                    (REG (bv 0 (bitvector 64)))	; Register: R13
                    (REG (bv 0 (bitvector 64)))	; Register: R14
                    (REG (bv 0 (bitvector 64)))	; Register: R15
                    (REG (bv 0 (bitvector 64)))	; Register: R16
                    (REG (bv 0 (bitvector 64)))	; Register: R17
                    (REG (bv 4925321866751609093 (bitvector 64)))	; Register: R18
                    (REG (bv 0 (bitvector 64)))	; Register: R19
                    (REG (bv 0 (bitvector 64)))	; Register: R20
                    (REG (bv 0 (bitvector 64)))	; Register: R21
                    (REG (bv 0 (bitvector 64)))	; Register: R22
                    (REG (bv 0 (bitvector 64)))	; Register: R23
                    (REG (bv 0 (bitvector 64)))	; Register: R24
                    (REG (bv 0 (bitvector 64)))	; Register: R25
                    (REG (bv 0 (bitvector 64)))	; Register: R26
                    (REG (bv 0 (bitvector 64)))	; Register: R27
                    (REG (bv 1152921505684312122 (bitvector 64)))	; Register: R28
                    (REG (bv 0 (bitvector 64)))	; Register: R29
                    (REG (bv 0 (bitvector 64)))	; Register: R30
                    (REG (bv 4194328 (bitvector 64)))	; Register: ip
                    )

	                 ; Memory
                   (vector-immutable
                    )

	                 ; Instruction Address
                   (bv 4194328 (bitvector 64))

	                 ; Operands
                   (vector-immutable
                    )
))

; Instruction: sub     x12, x22, x0
(define c52-r0_7 (make-run	 ; Registers
	                 (vector-immutable
                    (REG (bv 1 (bitvector 8)))	; Register: ProcState_C
                    (REG (bv 0 (bitvector 8)))	; Register: ProcState_N
                    (REG (bv 0 (bitvector 8)))	; Register: ProcState_V
                    (REG (bv 1 (bitvector 8)))	; Register: ProcState_Z
                    (REG (bv 0 (bitvector 64)))	; Register: SP_EL0
                    (REG (bv 0 (bitvector 64)))	; Register: R0
                    (REG (bv 0 (bitvector 64)))	; Register: R1
                    (REG (bv 0 (bitvector 64)))	; Register: R2
                    (REG (bv 17293822570174939062 (bitvector 64)))	; Register: R3
                    (REG (bv 0 (bitvector 64)))	; Register: R4
                    (REG (bv 0 (bitvector 64)))	; Register: R5
                    (REG (bv 0 (bitvector 64)))	; Register: R6
                    (REG (bv 0 (bitvector 64)))	; Register: R7
                    (REG (bv 17293822570174939062 (bitvector 64)))	; Register: R8
                    (REG (bv 0 (bitvector 64)))	; Register: R9
                    (REG (bv 0 (bitvector 64)))	; Register: R10
                    (REG (bv 13521422209107686571 (bitvector 64)))	; Register: R11
                    (REG (bv 0 (bitvector 64)))	; Register: R12
                    (REG (bv 0 (bitvector 64)))	; Register: R13
                    (REG (bv 0 (bitvector 64)))	; Register: R14
                    (REG (bv 0 (bitvector 64)))	; Register: R15
                    (REG (bv 0 (bitvector 64)))	; Register: R16
                    (REG (bv 0 (bitvector 64)))	; Register: R17
                    (REG (bv 4925321866751609093 (bitvector 64)))	; Register: R18
                    (REG (bv 0 (bitvector 64)))	; Register: R19
                    (REG (bv 0 (bitvector 64)))	; Register: R20
                    (REG (bv 0 (bitvector 64)))	; Register: R21
                    (REG (bv 0 (bitvector 64)))	; Register: R22
                    (REG (bv 0 (bitvector 64)))	; Register: R23
                    (REG (bv 0 (bitvector 64)))	; Register: R24
                    (REG (bv 0 (bitvector 64)))	; Register: R25
                    (REG (bv 0 (bitvector 64)))	; Register: R26
                    (REG (bv 0 (bitvector 64)))	; Register: R27
                    (REG (bv 1152921505684312122 (bitvector 64)))	; Register: R28
                    (REG (bv 0 (bitvector 64)))	; Register: R29
                    (REG (bv 0 (bitvector 64)))	; Register: R30
                    (REG (bv 4194332 (bitvector 64)))	; Register: ip
                    )

	                 ; Memory
                   (vector-immutable
                    )

	                 ; Instruction Address
                   (bv 4194332 (bitvector 64))

	                 ; Operands
                   (vector-immutable
                    (OPERAND (bv 0 (bitvector 64)))
                    (OPERAND (bv 0 (bitvector 64)))
                    (OPERAND (bv 0 (bitvector 64)))
                    (OPERAND (bv 0 (bitvector 64)))
                    )
))

; Instruction: and     x25, x0, x14
(define c52-r0_8 (make-run	 ; Registers
	                 (vector-immutable
                    (REG (bv 1 (bitvector 8)))	; Register: ProcState_C
                    (REG (bv 0 (bitvector 8)))	; Register: ProcState_N
                    (REG (bv 0 (bitvector 8)))	; Register: ProcState_V
                    (REG (bv 1 (bitvector 8)))	; Register: ProcState_Z
                    (REG (bv 0 (bitvector 64)))	; Register: SP_EL0
                    (REG (bv 0 (bitvector 64)))	; Register: R0
                    (REG (bv 0 (bitvector 64)))	; Register: R1
                    (REG (bv 0 (bitvector 64)))	; Register: R2
                    (REG (bv 17293822570174939062 (bitvector 64)))	; Register: R3
                    (REG (bv 0 (bitvector 64)))	; Register: R4
                    (REG (bv 0 (bitvector 64)))	; Register: R5
                    (REG (bv 0 (bitvector 64)))	; Register: R6
                    (REG (bv 0 (bitvector 64)))	; Register: R7
                    (REG (bv 17293822570174939062 (bitvector 64)))	; Register: R8
                    (REG (bv 0 (bitvector 64)))	; Register: R9
                    (REG (bv 0 (bitvector 64)))	; Register: R10
                    (REG (bv 13521422209107686571 (bitvector 64)))	; Register: R11
                    (REG (bv 0 (bitvector 64)))	; Register: R12
                    (REG (bv 0 (bitvector 64)))	; Register: R13
                    (REG (bv 0 (bitvector 64)))	; Register: R14
                    (REG (bv 0 (bitvector 64)))	; Register: R15
                    (REG (bv 0 (bitvector 64)))	; Register: R16
                    (REG (bv 0 (bitvector 64)))	; Register: R17
                    (REG (bv 4925321866751609093 (bitvector 64)))	; Register: R18
                    (REG (bv 0 (bitvector 64)))	; Register: R19
                    (REG (bv 0 (bitvector 64)))	; Register: R20
                    (REG (bv 0 (bitvector 64)))	; Register: R21
                    (REG (bv 0 (bitvector 64)))	; Register: R22
                    (REG (bv 0 (bitvector 64)))	; Register: R23
                    (REG (bv 0 (bitvector 64)))	; Register: R24
                    (REG (bv 0 (bitvector 64)))	; Register: R25
                    (REG (bv 0 (bitvector 64)))	; Register: R26
                    (REG (bv 0 (bitvector 64)))	; Register: R27
                    (REG (bv 1152921505684312122 (bitvector 64)))	; Register: R28
                    (REG (bv 0 (bitvector 64)))	; Register: R29
                    (REG (bv 0 (bitvector 64)))	; Register: R30
                    (REG (bv 4194336 (bitvector 64)))	; Register: ip
                    )

	                 ; Memory
                   (vector-immutable
                    )

	                 ; Instruction Address
                   (bv 4194336 (bitvector 64))

	                 ; Operands
                   (vector-immutable
                    (OPERAND (bv 0 (bitvector 64)))
                    (OPERAND (bv 0 (bitvector 64)))
                    (OPERAND (bv 0 (bitvector 64)))
                    (OPERAND (bv 0 (bitvector 64)))
                    )
))

; Instruction: and     x17, x19, x22
(define c52-r0_9 (make-run	 ; Registers
	                 (vector-immutable
                    (REG (bv 1 (bitvector 8)))	; Register: ProcState_C
                    (REG (bv 0 (bitvector 8)))	; Register: ProcState_N
                    (REG (bv 0 (bitvector 8)))	; Register: ProcState_V
                    (REG (bv 1 (bitvector 8)))	; Register: ProcState_Z
                    (REG (bv 0 (bitvector 64)))	; Register: SP_EL0
                    (REG (bv 0 (bitvector 64)))	; Register: R0
                    (REG (bv 0 (bitvector 64)))	; Register: R1
                    (REG (bv 0 (bitvector 64)))	; Register: R2
                    (REG (bv 17293822570174939062 (bitvector 64)))	; Register: R3
                    (REG (bv 0 (bitvector 64)))	; Register: R4
                    (REG (bv 0 (bitvector 64)))	; Register: R5
                    (REG (bv 0 (bitvector 64)))	; Register: R6
                    (REG (bv 0 (bitvector 64)))	; Register: R7
                    (REG (bv 17293822570174939062 (bitvector 64)))	; Register: R8
                    (REG (bv 0 (bitvector 64)))	; Register: R9
                    (REG (bv 0 (bitvector 64)))	; Register: R10
                    (REG (bv 13521422209107686571 (bitvector 64)))	; Register: R11
                    (REG (bv 0 (bitvector 64)))	; Register: R12
                    (REG (bv 0 (bitvector 64)))	; Register: R13
                    (REG (bv 0 (bitvector 64)))	; Register: R14
                    (REG (bv 0 (bitvector 64)))	; Register: R15
                    (REG (bv 0 (bitvector 64)))	; Register: R16
                    (REG (bv 0 (bitvector 64)))	; Register: R17
                    (REG (bv 4925321866751609093 (bitvector 64)))	; Register: R18
                    (REG (bv 0 (bitvector 64)))	; Register: R19
                    (REG (bv 0 (bitvector 64)))	; Register: R20
                    (REG (bv 0 (bitvector 64)))	; Register: R21
                    (REG (bv 0 (bitvector 64)))	; Register: R22
                    (REG (bv 0 (bitvector 64)))	; Register: R23
                    (REG (bv 0 (bitvector 64)))	; Register: R24
                    (REG (bv 0 (bitvector 64)))	; Register: R25
                    (REG (bv 0 (bitvector 64)))	; Register: R26
                    (REG (bv 0 (bitvector 64)))	; Register: R27
                    (REG (bv 1152921505684312122 (bitvector 64)))	; Register: R28
                    (REG (bv 0 (bitvector 64)))	; Register: R29
                    (REG (bv 0 (bitvector 64)))	; Register: R30
                    (REG (bv 4194340 (bitvector 64)))	; Register: ip
                    )

	                 ; Memory
                   (vector-immutable
                    )

	                 ; Instruction Address
                   (bv 4194340 (bitvector 64))

	                 ; Operands
                   (vector-immutable
                    (OPERAND (bv 0 (bitvector 64)))
                    (OPERAND (bv 0 (bitvector 64)))
                    (OPERAND (bv 0 (bitvector 64)))
                    (OPERAND (bv 0 (bitvector 64)))
                    )
))

; Instruction: ldr     x10, [x11, x18]
(define c52-r0_10 (make-run	 ; Registers
	                  (vector-immutable
                     (REG (bv 1 (bitvector 8)))	; Register: ProcState_C
                     (REG (bv 0 (bitvector 8)))	; Register: ProcState_N
                     (REG (bv 0 (bitvector 8)))	; Register: ProcState_V
                     (REG (bv 1 (bitvector 8)))	; Register: ProcState_Z
                     (REG (bv 0 (bitvector 64)))	; Register: SP_EL0
                     (REG (bv 0 (bitvector 64)))	; Register: R0
                     (REG (bv 0 (bitvector 64)))	; Register: R1
                     (REG (bv 0 (bitvector 64)))	; Register: R2
                     (REG (bv 17293822570174939062 (bitvector 64)))	; Register: R3
                     (REG (bv 0 (bitvector 64)))	; Register: R4
                     (REG (bv 0 (bitvector 64)))	; Register: R5
                     (REG (bv 0 (bitvector 64)))	; Register: R6
                     (REG (bv 0 (bitvector 64)))	; Register: R7
                     (REG (bv 17293822570174939062 (bitvector 64)))	; Register: R8
                     (REG (bv 0 (bitvector 64)))	; Register: R9
                     (REG (bv 0 (bitvector 64)))	; Register: R10
                     (REG (bv 13521422209107686571 (bitvector 64)))	; Register: R11
                     (REG (bv 0 (bitvector 64)))	; Register: R12
                     (REG (bv 0 (bitvector 64)))	; Register: R13
                     (REG (bv 0 (bitvector 64)))	; Register: R14
                     (REG (bv 0 (bitvector 64)))	; Register: R15
                     (REG (bv 0 (bitvector 64)))	; Register: R16
                     (REG (bv 0 (bitvector 64)))	; Register: R17
                     (REG (bv 4925321866751609093 (bitvector 64)))	; Register: R18
                     (REG (bv 0 (bitvector 64)))	; Register: R19
                     (REG (bv 0 (bitvector 64)))	; Register: R20
                     (REG (bv 0 (bitvector 64)))	; Register: R21
                     (REG (bv 0 (bitvector 64)))	; Register: R22
                     (REG (bv 0 (bitvector 64)))	; Register: R23
                     (REG (bv 0 (bitvector 64)))	; Register: R24
                     (REG (bv 0 (bitvector 64)))	; Register: R25
                     (REG (bv 0 (bitvector 64)))	; Register: R26
                     (REG (bv 0 (bitvector 64)))	; Register: R27
                     (REG (bv 1152921505684312122 (bitvector 64)))	; Register: R28
                     (REG (bv 0 (bitvector 64)))	; Register: R29
                     (REG (bv 0 (bitvector 64)))	; Register: R30
                     (REG (bv 4194344 (bitvector 64)))	; Register: ip
                     )

	                  ; Memory
                    (vector-immutable
                     )

	                  ; Instruction Address
                    (bv 4194344 (bitvector 64))

	                  ; Operands
                    (vector-immutable
                     (OPERAND (bv 0 (bitvector 64)))
                     (OPERAND (bv 2149744048 (bitvector 64)))
                     (OPERAND (bv 0 (bitvector 64)))
                     )
))

(define c52-r0 (list c52-r0_0 c52-r0_1 c52-r0_2 c52-r0_3 c52-r0_4 c52-r0_5 c52-r0_6 c52-r0_7 c52-r0_8 c52-r0_9 c52-r0_10))


; Instruction: add     x29, x2, x25
(define c52-r1_0 (make-run	 ; Registers
	                 (vector-immutable
                    (REG (bv 0 (bitvector 8)))	; Register: ProcState_C
                    (REG (bv 0 (bitvector 8)))	; Register: ProcState_N
                    (REG (bv 0 (bitvector 8)))	; Register: ProcState_V
                    (REG (bv 0 (bitvector 8)))	; Register: ProcState_Z
                    (REG (bv 0 (bitvector 64)))	; Register: SP_EL0
                    (REG (bv 0 (bitvector 64)))	; Register: R0
                    (REG (bv 0 (bitvector 64)))	; Register: R1
                    (REG (bv 0 (bitvector 64)))	; Register: R2
                    (REG (bv 6917388290822336245 (bitvector 64)))	; Register: R3
                    (REG (bv 0 (bitvector 64)))	; Register: R4
                    (REG (bv 0 (bitvector 64)))	; Register: R5
                    (REG (bv 0 (bitvector 64)))	; Register: R6
                    (REG (bv 0 (bitvector 64)))	; Register: R7
                    (REG (bv 0 (bitvector 64)))	; Register: R8
                    (REG (bv 0 (bitvector 64)))	; Register: R9
                    (REG (bv 0 (bitvector 64)))	; Register: R10
                    (REG (bv 360284672996597132 (bitvector 64)))	; Register: R11
                    (REG (bv 0 (bitvector 64)))	; Register: R12
                    (REG (bv 0 (bitvector 64)))	; Register: R13
                    (REG (bv 0 (bitvector 64)))	; Register: R14
                    (REG (bv 0 (bitvector 64)))	; Register: R15
                    (REG (bv 0 (bitvector 64)))	; Register: R16
                    (REG (bv 0 (bitvector 64)))	; Register: R17
                    (REG (bv 18086459402862731252 (bitvector 64)))	; Register: R18
                    (REG (bv 0 (bitvector 64)))	; Register: R19
                    (REG (bv 0 (bitvector 64)))	; Register: R20
                    (REG (bv 0 (bitvector 64)))	; Register: R21
                    (REG (bv 0 (bitvector 64)))	; Register: R22
                    (REG (bv 0 (bitvector 64)))	; Register: R23
                    (REG (bv 0 (bitvector 64)))	; Register: R24
                    (REG (bv 0 (bitvector 64)))	; Register: R25
                    (REG (bv 0 (bitvector 64)))	; Register: R26
                    (REG (bv 0 (bitvector 64)))	; Register: R27
                    (REG (bv 11529355785036947499 (bitvector 64)))	; Register: R28
                    (REG (bv 0 (bitvector 64)))	; Register: R29
                    (REG (bv 0 (bitvector 64)))	; Register: R30
                    (REG (bv 4194304 (bitvector 64)))	; Register: ip
                    )

	                 ; Memory
                   (vector-immutable
                    )

	                 ; Instruction Address
                   (bv 4194304 (bitvector 64))

	                 ; Operands
                   (vector-immutable
                    (OPERAND (bv 0 (bitvector 64)))
                    (OPERAND (bv 0 (bitvector 64)))
                    (OPERAND (bv 0 (bitvector 64)))
                    (OPERAND (bv 0 (bitvector 64)))
                    )
))

; Instruction: and     x29, x22, x18
(define c52-r1_1 (make-run	 ; Registers
	                 (vector-immutable
                    (REG (bv 0 (bitvector 8)))	; Register: ProcState_C
                    (REG (bv 0 (bitvector 8)))	; Register: ProcState_N
                    (REG (bv 0 (bitvector 8)))	; Register: ProcState_V
                    (REG (bv 0 (bitvector 8)))	; Register: ProcState_Z
                    (REG (bv 0 (bitvector 64)))	; Register: SP_EL0
                    (REG (bv 0 (bitvector 64)))	; Register: R0
                    (REG (bv 0 (bitvector 64)))	; Register: R1
                    (REG (bv 0 (bitvector 64)))	; Register: R2
                    (REG (bv 6917388290822336245 (bitvector 64)))	; Register: R3
                    (REG (bv 0 (bitvector 64)))	; Register: R4
                    (REG (bv 0 (bitvector 64)))	; Register: R5
                    (REG (bv 0 (bitvector 64)))	; Register: R6
                    (REG (bv 0 (bitvector 64)))	; Register: R7
                    (REG (bv 0 (bitvector 64)))	; Register: R8
                    (REG (bv 0 (bitvector 64)))	; Register: R9
                    (REG (bv 0 (bitvector 64)))	; Register: R10
                    (REG (bv 360284672996597132 (bitvector 64)))	; Register: R11
                    (REG (bv 0 (bitvector 64)))	; Register: R12
                    (REG (bv 0 (bitvector 64)))	; Register: R13
                    (REG (bv 0 (bitvector 64)))	; Register: R14
                    (REG (bv 0 (bitvector 64)))	; Register: R15
                    (REG (bv 0 (bitvector 64)))	; Register: R16
                    (REG (bv 0 (bitvector 64)))	; Register: R17
                    (REG (bv 18086459402862731252 (bitvector 64)))	; Register: R18
                    (REG (bv 0 (bitvector 64)))	; Register: R19
                    (REG (bv 0 (bitvector 64)))	; Register: R20
                    (REG (bv 0 (bitvector 64)))	; Register: R21
                    (REG (bv 0 (bitvector 64)))	; Register: R22
                    (REG (bv 0 (bitvector 64)))	; Register: R23
                    (REG (bv 0 (bitvector 64)))	; Register: R24
                    (REG (bv 0 (bitvector 64)))	; Register: R25
                    (REG (bv 0 (bitvector 64)))	; Register: R26
                    (REG (bv 0 (bitvector 64)))	; Register: R27
                    (REG (bv 11529355785036947499 (bitvector 64)))	; Register: R28
                    (REG (bv 0 (bitvector 64)))	; Register: R29
                    (REG (bv 0 (bitvector 64)))	; Register: R30
                    (REG (bv 4194308 (bitvector 64)))	; Register: ip
                    )

	                 ; Memory
                   (vector-immutable
                    )

	                 ; Instruction Address
                   (bv 4194308 (bitvector 64))

	                 ; Operands
                   (vector-immutable
                    (OPERAND (bv 0 (bitvector 64)))
                    (OPERAND (bv 18086459402862731252 (bitvector 64)))
                    (OPERAND (bv 0 (bitvector 64)))
                    (OPERAND (bv 0 (bitvector 64)))
                    )
))

; Instruction: add     x8, x3, x6
(define c52-r1_2 (make-run	 ; Registers
	                 (vector-immutable
                    (REG (bv 0 (bitvector 8)))	; Register: ProcState_C
                    (REG (bv 0 (bitvector 8)))	; Register: ProcState_N
                    (REG (bv 0 (bitvector 8)))	; Register: ProcState_V
                    (REG (bv 0 (bitvector 8)))	; Register: ProcState_Z
                    (REG (bv 0 (bitvector 64)))	; Register: SP_EL0
                    (REG (bv 0 (bitvector 64)))	; Register: R0
                    (REG (bv 0 (bitvector 64)))	; Register: R1
                    (REG (bv 0 (bitvector 64)))	; Register: R2
                    (REG (bv 6917388290822336245 (bitvector 64)))	; Register: R3
                    (REG (bv 0 (bitvector 64)))	; Register: R4
                    (REG (bv 0 (bitvector 64)))	; Register: R5
                    (REG (bv 0 (bitvector 64)))	; Register: R6
                    (REG (bv 0 (bitvector 64)))	; Register: R7
                    (REG (bv 0 (bitvector 64)))	; Register: R8
                    (REG (bv 0 (bitvector 64)))	; Register: R9
                    (REG (bv 0 (bitvector 64)))	; Register: R10
                    (REG (bv 360284672996597132 (bitvector 64)))	; Register: R11
                    (REG (bv 0 (bitvector 64)))	; Register: R12
                    (REG (bv 0 (bitvector 64)))	; Register: R13
                    (REG (bv 0 (bitvector 64)))	; Register: R14
                    (REG (bv 0 (bitvector 64)))	; Register: R15
                    (REG (bv 0 (bitvector 64)))	; Register: R16
                    (REG (bv 0 (bitvector 64)))	; Register: R17
                    (REG (bv 18086459402862731252 (bitvector 64)))	; Register: R18
                    (REG (bv 0 (bitvector 64)))	; Register: R19
                    (REG (bv 0 (bitvector 64)))	; Register: R20
                    (REG (bv 0 (bitvector 64)))	; Register: R21
                    (REG (bv 0 (bitvector 64)))	; Register: R22
                    (REG (bv 0 (bitvector 64)))	; Register: R23
                    (REG (bv 0 (bitvector 64)))	; Register: R24
                    (REG (bv 0 (bitvector 64)))	; Register: R25
                    (REG (bv 0 (bitvector 64)))	; Register: R26
                    (REG (bv 0 (bitvector 64)))	; Register: R27
                    (REG (bv 11529355785036947499 (bitvector 64)))	; Register: R28
                    (REG (bv 0 (bitvector 64)))	; Register: R29
                    (REG (bv 0 (bitvector 64)))	; Register: R30
                    (REG (bv 4194312 (bitvector 64)))	; Register: ip
                    )

	                 ; Memory
                   (vector-immutable
                    )

	                 ; Instruction Address
                   (bv 4194312 (bitvector 64))

	                 ; Operands
                   (vector-immutable
                    (OPERAND (bv 0 (bitvector 64)))
                    (OPERAND (bv 6917388290822336245 (bitvector 64)))
                    (OPERAND (bv 0 (bitvector 64)))
                    (OPERAND (bv 6917388290822336245 (bitvector 64)))
                    )
))

; Instruction: cmp     x4, x16
(define c52-r1_3 (make-run	 ; Registers
	                 (vector-immutable
                    (REG (bv 0 (bitvector 8)))	; Register: ProcState_C
                    (REG (bv 0 (bitvector 8)))	; Register: ProcState_N
                    (REG (bv 0 (bitvector 8)))	; Register: ProcState_V
                    (REG (bv 0 (bitvector 8)))	; Register: ProcState_Z
                    (REG (bv 0 (bitvector 64)))	; Register: SP_EL0
                    (REG (bv 0 (bitvector 64)))	; Register: R0
                    (REG (bv 0 (bitvector 64)))	; Register: R1
                    (REG (bv 0 (bitvector 64)))	; Register: R2
                    (REG (bv 6917388290822336245 (bitvector 64)))	; Register: R3
                    (REG (bv 0 (bitvector 64)))	; Register: R4
                    (REG (bv 0 (bitvector 64)))	; Register: R5
                    (REG (bv 0 (bitvector 64)))	; Register: R6
                    (REG (bv 0 (bitvector 64)))	; Register: R7
                    (REG (bv 6917388290822336245 (bitvector 64)))	; Register: R8
                    (REG (bv 0 (bitvector 64)))	; Register: R9
                    (REG (bv 0 (bitvector 64)))	; Register: R10
                    (REG (bv 360284672996597132 (bitvector 64)))	; Register: R11
                    (REG (bv 0 (bitvector 64)))	; Register: R12
                    (REG (bv 0 (bitvector 64)))	; Register: R13
                    (REG (bv 0 (bitvector 64)))	; Register: R14
                    (REG (bv 0 (bitvector 64)))	; Register: R15
                    (REG (bv 0 (bitvector 64)))	; Register: R16
                    (REG (bv 0 (bitvector 64)))	; Register: R17
                    (REG (bv 18086459402862731252 (bitvector 64)))	; Register: R18
                    (REG (bv 0 (bitvector 64)))	; Register: R19
                    (REG (bv 0 (bitvector 64)))	; Register: R20
                    (REG (bv 0 (bitvector 64)))	; Register: R21
                    (REG (bv 0 (bitvector 64)))	; Register: R22
                    (REG (bv 0 (bitvector 64)))	; Register: R23
                    (REG (bv 0 (bitvector 64)))	; Register: R24
                    (REG (bv 0 (bitvector 64)))	; Register: R25
                    (REG (bv 0 (bitvector 64)))	; Register: R26
                    (REG (bv 0 (bitvector 64)))	; Register: R27
                    (REG (bv 11529355785036947499 (bitvector 64)))	; Register: R28
                    (REG (bv 0 (bitvector 64)))	; Register: R29
                    (REG (bv 0 (bitvector 64)))	; Register: R30
                    (REG (bv 4194316 (bitvector 64)))	; Register: ip
                    )

	                 ; Memory
                   (vector-immutable
                    )

	                 ; Instruction Address
                   (bv 4194316 (bitvector 64))

	                 ; Operands
                   (vector-immutable
                    (OPERAND (bv 0 (bitvector 8)))
                    (OPERAND (bv 0 (bitvector 8)))
                    (OPERAND (bv 0 (bitvector 8)))
                    (OPERAND (bv 0 (bitvector 8)))
                    (OPERAND (bv 0 (bitvector 64)))
                    (OPERAND (bv 0 (bitvector 64)))
                    )
))

; Instruction: b.ne    #0x400014
(define c52-r1_4 (make-run	 ; Registers
	                 (vector-immutable
                    (REG (bv 1 (bitvector 8)))	; Register: ProcState_C
                    (REG (bv 0 (bitvector 8)))	; Register: ProcState_N
                    (REG (bv 0 (bitvector 8)))	; Register: ProcState_V
                    (REG (bv 1 (bitvector 8)))	; Register: ProcState_Z
                    (REG (bv 0 (bitvector 64)))	; Register: SP_EL0
                    (REG (bv 0 (bitvector 64)))	; Register: R0
                    (REG (bv 0 (bitvector 64)))	; Register: R1
                    (REG (bv 0 (bitvector 64)))	; Register: R2
                    (REG (bv 6917388290822336245 (bitvector 64)))	; Register: R3
                    (REG (bv 0 (bitvector 64)))	; Register: R4
                    (REG (bv 0 (bitvector 64)))	; Register: R5
                    (REG (bv 0 (bitvector 64)))	; Register: R6
                    (REG (bv 0 (bitvector 64)))	; Register: R7
                    (REG (bv 6917388290822336245 (bitvector 64)))	; Register: R8
                    (REG (bv 0 (bitvector 64)))	; Register: R9
                    (REG (bv 0 (bitvector 64)))	; Register: R10
                    (REG (bv 360284672996597132 (bitvector 64)))	; Register: R11
                    (REG (bv 0 (bitvector 64)))	; Register: R12
                    (REG (bv 0 (bitvector 64)))	; Register: R13
                    (REG (bv 0 (bitvector 64)))	; Register: R14
                    (REG (bv 0 (bitvector 64)))	; Register: R15
                    (REG (bv 0 (bitvector 64)))	; Register: R16
                    (REG (bv 0 (bitvector 64)))	; Register: R17
                    (REG (bv 18086459402862731252 (bitvector 64)))	; Register: R18
                    (REG (bv 0 (bitvector 64)))	; Register: R19
                    (REG (bv 0 (bitvector 64)))	; Register: R20
                    (REG (bv 0 (bitvector 64)))	; Register: R21
                    (REG (bv 0 (bitvector 64)))	; Register: R22
                    (REG (bv 0 (bitvector 64)))	; Register: R23
                    (REG (bv 0 (bitvector 64)))	; Register: R24
                    (REG (bv 0 (bitvector 64)))	; Register: R25
                    (REG (bv 0 (bitvector 64)))	; Register: R26
                    (REG (bv 0 (bitvector 64)))	; Register: R27
                    (REG (bv 11529355785036947499 (bitvector 64)))	; Register: R28
                    (REG (bv 0 (bitvector 64)))	; Register: R29
                    (REG (bv 0 (bitvector 64)))	; Register: R30
                    (REG (bv 4194320 (bitvector 64)))	; Register: ip
                    )

	                 ; Memory
                   (vector-immutable
                    )

	                 ; Instruction Address
                   (bv 4194320 (bitvector 64))

	                 ; Operands
                   (vector-immutable
                    )
))

; Instruction: str     x0, [x28, x3]
(define c52-r1_5 (make-run	 ; Registers
	                 (vector-immutable
                    (REG (bv 1 (bitvector 8)))	; Register: ProcState_C
                    (REG (bv 0 (bitvector 8)))	; Register: ProcState_N
                    (REG (bv 0 (bitvector 8)))	; Register: ProcState_V
                    (REG (bv 1 (bitvector 8)))	; Register: ProcState_Z
                    (REG (bv 0 (bitvector 64)))	; Register: SP_EL0
                    (REG (bv 0 (bitvector 64)))	; Register: R0
                    (REG (bv 0 (bitvector 64)))	; Register: R1
                    (REG (bv 0 (bitvector 64)))	; Register: R2
                    (REG (bv 6917388290822336245 (bitvector 64)))	; Register: R3
                    (REG (bv 0 (bitvector 64)))	; Register: R4
                    (REG (bv 0 (bitvector 64)))	; Register: R5
                    (REG (bv 0 (bitvector 64)))	; Register: R6
                    (REG (bv 0 (bitvector 64)))	; Register: R7
                    (REG (bv 6917388290822336245 (bitvector 64)))	; Register: R8
                    (REG (bv 0 (bitvector 64)))	; Register: R9
                    (REG (bv 0 (bitvector 64)))	; Register: R10
                    (REG (bv 360284672996597132 (bitvector 64)))	; Register: R11
                    (REG (bv 0 (bitvector 64)))	; Register: R12
                    (REG (bv 0 (bitvector 64)))	; Register: R13
                    (REG (bv 0 (bitvector 64)))	; Register: R14
                    (REG (bv 0 (bitvector 64)))	; Register: R15
                    (REG (bv 0 (bitvector 64)))	; Register: R16
                    (REG (bv 0 (bitvector 64)))	; Register: R17
                    (REG (bv 18086459402862731252 (bitvector 64)))	; Register: R18
                    (REG (bv 0 (bitvector 64)))	; Register: R19
                    (REG (bv 0 (bitvector 64)))	; Register: R20
                    (REG (bv 0 (bitvector 64)))	; Register: R21
                    (REG (bv 0 (bitvector 64)))	; Register: R22
                    (REG (bv 0 (bitvector 64)))	; Register: R23
                    (REG (bv 0 (bitvector 64)))	; Register: R24
                    (REG (bv 0 (bitvector 64)))	; Register: R25
                    (REG (bv 0 (bitvector 64)))	; Register: R26
                    (REG (bv 0 (bitvector 64)))	; Register: R27
                    (REG (bv 11529355785036947499 (bitvector 64)))	; Register: R28
                    (REG (bv 0 (bitvector 64)))	; Register: R29
                    (REG (bv 0 (bitvector 64)))	; Register: R30
                    (REG (bv 4194324 (bitvector 64)))	; Register: ip
                    )

	                 ; Memory
                   (vector-immutable
                    )

	                 ; Instruction Address
                   (bv 4194324 (bitvector 64))

	                 ; Operands
                   (vector-immutable
                    (OPERAND (bv 0 (bitvector 64)))
                    (OPERAND (bv 2149732128 (bitvector 64)))
                    )
))

; Instruction: nop     
(define c52-r1_6 (make-run	 ; Registers
	                 (vector-immutable
                    (REG (bv 1 (bitvector 8)))	; Register: ProcState_C
                    (REG (bv 0 (bitvector 8)))	; Register: ProcState_N
                    (REG (bv 0 (bitvector 8)))	; Register: ProcState_V
                    (REG (bv 1 (bitvector 8)))	; Register: ProcState_Z
                    (REG (bv 0 (bitvector 64)))	; Register: SP_EL0
                    (REG (bv 0 (bitvector 64)))	; Register: R0
                    (REG (bv 0 (bitvector 64)))	; Register: R1
                    (REG (bv 0 (bitvector 64)))	; Register: R2
                    (REG (bv 6917388290822336245 (bitvector 64)))	; Register: R3
                    (REG (bv 0 (bitvector 64)))	; Register: R4
                    (REG (bv 0 (bitvector 64)))	; Register: R5
                    (REG (bv 0 (bitvector 64)))	; Register: R6
                    (REG (bv 0 (bitvector 64)))	; Register: R7
                    (REG (bv 6917388290822336245 (bitvector 64)))	; Register: R8
                    (REG (bv 0 (bitvector 64)))	; Register: R9
                    (REG (bv 0 (bitvector 64)))	; Register: R10
                    (REG (bv 360284672996597132 (bitvector 64)))	; Register: R11
                    (REG (bv 0 (bitvector 64)))	; Register: R12
                    (REG (bv 0 (bitvector 64)))	; Register: R13
                    (REG (bv 0 (bitvector 64)))	; Register: R14
                    (REG (bv 0 (bitvector 64)))	; Register: R15
                    (REG (bv 0 (bitvector 64)))	; Register: R16
                    (REG (bv 0 (bitvector 64)))	; Register: R17
                    (REG (bv 18086459402862731252 (bitvector 64)))	; Register: R18
                    (REG (bv 0 (bitvector 64)))	; Register: R19
                    (REG (bv 0 (bitvector 64)))	; Register: R20
                    (REG (bv 0 (bitvector 64)))	; Register: R21
                    (REG (bv 0 (bitvector 64)))	; Register: R22
                    (REG (bv 0 (bitvector 64)))	; Register: R23
                    (REG (bv 0 (bitvector 64)))	; Register: R24
                    (REG (bv 0 (bitvector 64)))	; Register: R25
                    (REG (bv 0 (bitvector 64)))	; Register: R26
                    (REG (bv 0 (bitvector 64)))	; Register: R27
                    (REG (bv 11529355785036947499 (bitvector 64)))	; Register: R28
                    (REG (bv 0 (bitvector 64)))	; Register: R29
                    (REG (bv 0 (bitvector 64)))	; Register: R30
                    (REG (bv 4194328 (bitvector 64)))	; Register: ip
                    )

	                 ; Memory
                   (vector-immutable
                    )

	                 ; Instruction Address
                   (bv 4194328 (bitvector 64))

	                 ; Operands
                   (vector-immutable
                    )
))

; Instruction: sub     x12, x22, x0
(define c52-r1_7 (make-run	 ; Registers
	                 (vector-immutable
                    (REG (bv 1 (bitvector 8)))	; Register: ProcState_C
                    (REG (bv 0 (bitvector 8)))	; Register: ProcState_N
                    (REG (bv 0 (bitvector 8)))	; Register: ProcState_V
                    (REG (bv 1 (bitvector 8)))	; Register: ProcState_Z
                    (REG (bv 0 (bitvector 64)))	; Register: SP_EL0
                    (REG (bv 0 (bitvector 64)))	; Register: R0
                    (REG (bv 0 (bitvector 64)))	; Register: R1
                    (REG (bv 0 (bitvector 64)))	; Register: R2
                    (REG (bv 6917388290822336245 (bitvector 64)))	; Register: R3
                    (REG (bv 0 (bitvector 64)))	; Register: R4
                    (REG (bv 0 (bitvector 64)))	; Register: R5
                    (REG (bv 0 (bitvector 64)))	; Register: R6
                    (REG (bv 0 (bitvector 64)))	; Register: R7
                    (REG (bv 6917388290822336245 (bitvector 64)))	; Register: R8
                    (REG (bv 0 (bitvector 64)))	; Register: R9
                    (REG (bv 0 (bitvector 64)))	; Register: R10
                    (REG (bv 360284672996597132 (bitvector 64)))	; Register: R11
                    (REG (bv 0 (bitvector 64)))	; Register: R12
                    (REG (bv 0 (bitvector 64)))	; Register: R13
                    (REG (bv 0 (bitvector 64)))	; Register: R14
                    (REG (bv 0 (bitvector 64)))	; Register: R15
                    (REG (bv 0 (bitvector 64)))	; Register: R16
                    (REG (bv 0 (bitvector 64)))	; Register: R17
                    (REG (bv 18086459402862731252 (bitvector 64)))	; Register: R18
                    (REG (bv 0 (bitvector 64)))	; Register: R19
                    (REG (bv 0 (bitvector 64)))	; Register: R20
                    (REG (bv 0 (bitvector 64)))	; Register: R21
                    (REG (bv 0 (bitvector 64)))	; Register: R22
                    (REG (bv 0 (bitvector 64)))	; Register: R23
                    (REG (bv 0 (bitvector 64)))	; Register: R24
                    (REG (bv 0 (bitvector 64)))	; Register: R25
                    (REG (bv 0 (bitvector 64)))	; Register: R26
                    (REG (bv 0 (bitvector 64)))	; Register: R27
                    (REG (bv 11529355785036947499 (bitvector 64)))	; Register: R28
                    (REG (bv 0 (bitvector 64)))	; Register: R29
                    (REG (bv 0 (bitvector 64)))	; Register: R30
                    (REG (bv 4194332 (bitvector 64)))	; Register: ip
                    )

	                 ; Memory
                   (vector-immutable
                    )

	                 ; Instruction Address
                   (bv 4194332 (bitvector 64))

	                 ; Operands
                   (vector-immutable
                    (OPERAND (bv 0 (bitvector 64)))
                    (OPERAND (bv 0 (bitvector 64)))
                    (OPERAND (bv 0 (bitvector 64)))
                    (OPERAND (bv 0 (bitvector 64)))
                    )
))

; Instruction: and     x25, x0, x14
(define c52-r1_8 (make-run	 ; Registers
	                 (vector-immutable
                    (REG (bv 1 (bitvector 8)))	; Register: ProcState_C
                    (REG (bv 0 (bitvector 8)))	; Register: ProcState_N
                    (REG (bv 0 (bitvector 8)))	; Register: ProcState_V
                    (REG (bv 1 (bitvector 8)))	; Register: ProcState_Z
                    (REG (bv 0 (bitvector 64)))	; Register: SP_EL0
                    (REG (bv 0 (bitvector 64)))	; Register: R0
                    (REG (bv 0 (bitvector 64)))	; Register: R1
                    (REG (bv 0 (bitvector 64)))	; Register: R2
                    (REG (bv 6917388290822336245 (bitvector 64)))	; Register: R3
                    (REG (bv 0 (bitvector 64)))	; Register: R4
                    (REG (bv 0 (bitvector 64)))	; Register: R5
                    (REG (bv 0 (bitvector 64)))	; Register: R6
                    (REG (bv 0 (bitvector 64)))	; Register: R7
                    (REG (bv 6917388290822336245 (bitvector 64)))	; Register: R8
                    (REG (bv 0 (bitvector 64)))	; Register: R9
                    (REG (bv 0 (bitvector 64)))	; Register: R10
                    (REG (bv 360284672996597132 (bitvector 64)))	; Register: R11
                    (REG (bv 0 (bitvector 64)))	; Register: R12
                    (REG (bv 0 (bitvector 64)))	; Register: R13
                    (REG (bv 0 (bitvector 64)))	; Register: R14
                    (REG (bv 0 (bitvector 64)))	; Register: R15
                    (REG (bv 0 (bitvector 64)))	; Register: R16
                    (REG (bv 0 (bitvector 64)))	; Register: R17
                    (REG (bv 18086459402862731252 (bitvector 64)))	; Register: R18
                    (REG (bv 0 (bitvector 64)))	; Register: R19
                    (REG (bv 0 (bitvector 64)))	; Register: R20
                    (REG (bv 0 (bitvector 64)))	; Register: R21
                    (REG (bv 0 (bitvector 64)))	; Register: R22
                    (REG (bv 0 (bitvector 64)))	; Register: R23
                    (REG (bv 0 (bitvector 64)))	; Register: R24
                    (REG (bv 0 (bitvector 64)))	; Register: R25
                    (REG (bv 0 (bitvector 64)))	; Register: R26
                    (REG (bv 0 (bitvector 64)))	; Register: R27
                    (REG (bv 11529355785036947499 (bitvector 64)))	; Register: R28
                    (REG (bv 0 (bitvector 64)))	; Register: R29
                    (REG (bv 0 (bitvector 64)))	; Register: R30
                    (REG (bv 4194336 (bitvector 64)))	; Register: ip
                    )

	                 ; Memory
                   (vector-immutable
                    )

	                 ; Instruction Address
                   (bv 4194336 (bitvector 64))

	                 ; Operands
                   (vector-immutable
                    (OPERAND (bv 0 (bitvector 64)))
                    (OPERAND (bv 0 (bitvector 64)))
                    (OPERAND (bv 0 (bitvector 64)))
                    (OPERAND (bv 0 (bitvector 64)))
                    )
))

; Instruction: and     x17, x19, x22
(define c52-r1_9 (make-run	 ; Registers
	                 (vector-immutable
                    (REG (bv 1 (bitvector 8)))	; Register: ProcState_C
                    (REG (bv 0 (bitvector 8)))	; Register: ProcState_N
                    (REG (bv 0 (bitvector 8)))	; Register: ProcState_V
                    (REG (bv 1 (bitvector 8)))	; Register: ProcState_Z
                    (REG (bv 0 (bitvector 64)))	; Register: SP_EL0
                    (REG (bv 0 (bitvector 64)))	; Register: R0
                    (REG (bv 0 (bitvector 64)))	; Register: R1
                    (REG (bv 0 (bitvector 64)))	; Register: R2
                    (REG (bv 6917388290822336245 (bitvector 64)))	; Register: R3
                    (REG (bv 0 (bitvector 64)))	; Register: R4
                    (REG (bv 0 (bitvector 64)))	; Register: R5
                    (REG (bv 0 (bitvector 64)))	; Register: R6
                    (REG (bv 0 (bitvector 64)))	; Register: R7
                    (REG (bv 6917388290822336245 (bitvector 64)))	; Register: R8
                    (REG (bv 0 (bitvector 64)))	; Register: R9
                    (REG (bv 0 (bitvector 64)))	; Register: R10
                    (REG (bv 360284672996597132 (bitvector 64)))	; Register: R11
                    (REG (bv 0 (bitvector 64)))	; Register: R12
                    (REG (bv 0 (bitvector 64)))	; Register: R13
                    (REG (bv 0 (bitvector 64)))	; Register: R14
                    (REG (bv 0 (bitvector 64)))	; Register: R15
                    (REG (bv 0 (bitvector 64)))	; Register: R16
                    (REG (bv 0 (bitvector 64)))	; Register: R17
                    (REG (bv 18086459402862731252 (bitvector 64)))	; Register: R18
                    (REG (bv 0 (bitvector 64)))	; Register: R19
                    (REG (bv 0 (bitvector 64)))	; Register: R20
                    (REG (bv 0 (bitvector 64)))	; Register: R21
                    (REG (bv 0 (bitvector 64)))	; Register: R22
                    (REG (bv 0 (bitvector 64)))	; Register: R23
                    (REG (bv 0 (bitvector 64)))	; Register: R24
                    (REG (bv 0 (bitvector 64)))	; Register: R25
                    (REG (bv 0 (bitvector 64)))	; Register: R26
                    (REG (bv 0 (bitvector 64)))	; Register: R27
                    (REG (bv 11529355785036947499 (bitvector 64)))	; Register: R28
                    (REG (bv 0 (bitvector 64)))	; Register: R29
                    (REG (bv 0 (bitvector 64)))	; Register: R30
                    (REG (bv 4194340 (bitvector 64)))	; Register: ip
                    )

	                 ; Memory
                   (vector-immutable
                    )

	                 ; Instruction Address
                   (bv 4194340 (bitvector 64))

	                 ; Operands
                   (vector-immutable
                    (OPERAND (bv 0 (bitvector 64)))
                    (OPERAND (bv 0 (bitvector 64)))
                    (OPERAND (bv 0 (bitvector 64)))
                    (OPERAND (bv 0 (bitvector 64)))
                    )
))

; Instruction: ldr     x10, [x11, x18]
(define c52-r1_10 (make-run	 ; Registers
	                  (vector-immutable
                     (REG (bv 1 (bitvector 8)))	; Register: ProcState_C
                     (REG (bv 0 (bitvector 8)))	; Register: ProcState_N
                     (REG (bv 0 (bitvector 8)))	; Register: ProcState_V
                     (REG (bv 1 (bitvector 8)))	; Register: ProcState_Z
                     (REG (bv 0 (bitvector 64)))	; Register: SP_EL0
                     (REG (bv 0 (bitvector 64)))	; Register: R0
                     (REG (bv 0 (bitvector 64)))	; Register: R1
                     (REG (bv 0 (bitvector 64)))	; Register: R2
                     (REG (bv 6917388290822336245 (bitvector 64)))	; Register: R3
                     (REG (bv 0 (bitvector 64)))	; Register: R4
                     (REG (bv 0 (bitvector 64)))	; Register: R5
                     (REG (bv 0 (bitvector 64)))	; Register: R6
                     (REG (bv 0 (bitvector 64)))	; Register: R7
                     (REG (bv 6917388290822336245 (bitvector 64)))	; Register: R8
                     (REG (bv 0 (bitvector 64)))	; Register: R9
                     (REG (bv 0 (bitvector 64)))	; Register: R10
                     (REG (bv 360284672996597132 (bitvector 64)))	; Register: R11
                     (REG (bv 0 (bitvector 64)))	; Register: R12
                     (REG (bv 0 (bitvector 64)))	; Register: R13
                     (REG (bv 0 (bitvector 64)))	; Register: R14
                     (REG (bv 0 (bitvector 64)))	; Register: R15
                     (REG (bv 0 (bitvector 64)))	; Register: R16
                     (REG (bv 0 (bitvector 64)))	; Register: R17
                     (REG (bv 18086459402862731252 (bitvector 64)))	; Register: R18
                     (REG (bv 0 (bitvector 64)))	; Register: R19
                     (REG (bv 0 (bitvector 64)))	; Register: R20
                     (REG (bv 0 (bitvector 64)))	; Register: R21
                     (REG (bv 0 (bitvector 64)))	; Register: R22
                     (REG (bv 0 (bitvector 64)))	; Register: R23
                     (REG (bv 0 (bitvector 64)))	; Register: R24
                     (REG (bv 0 (bitvector 64)))	; Register: R25
                     (REG (bv 0 (bitvector 64)))	; Register: R26
                     (REG (bv 0 (bitvector 64)))	; Register: R27
                     (REG (bv 11529355785036947499 (bitvector 64)))	; Register: R28
                     (REG (bv 0 (bitvector 64)))	; Register: R29
                     (REG (bv 0 (bitvector 64)))	; Register: R30
                     (REG (bv 4194344 (bitvector 64)))	; Register: ip
                     )

	                  ; Memory
                    (vector-immutable
                     )

	                  ; Instruction Address
                    (bv 4194344 (bitvector 64))

	                  ; Operands
                    (vector-immutable
                     (OPERAND (bv 0 (bitvector 64)))
                     (OPERAND (bv 2149776768 (bitvector 64)))
                     (OPERAND (bv 0 (bitvector 64)))
                     )
))

(define c52-r1 (list c52-r1_0 c52-r1_1 c52-r1_2 c52-r1_3 c52-r1_4 c52-r1_5 c52-r1_6 c52-r1_7 c52-r1_8 c52-r1_9 c52-r1_10))



; Instruction: add     x29, x2, x25
(define p121-r0_0 (make-run	 ; Registers
	                  (vector-immutable
                     (REG (bv 0 (bitvector 8)))	; Register: ProcState_C
                     (REG (bv 0 (bitvector 8)))	; Register: ProcState_N
                     (REG (bv 0 (bitvector 8)))	; Register: ProcState_V
                     (REG (bv 0 (bitvector 8)))	; Register: ProcState_Z
                     (REG (bv 0 (bitvector 64)))	; Register: SP_EL0
                     (REG (bv 0 (bitvector 64)))	; Register: R0
                     (REG (bv 0 (bitvector 64)))	; Register: R1
                     (REG (bv 0 (bitvector 64)))	; Register: R2
                     (REG (bv 18374651297449127670 (bitvector 64)))	; Register: R3
                     (REG (bv 0 (bitvector 64)))	; Register: R4
                     (REG (bv 0 (bitvector 64)))	; Register: R5
                     (REG (bv 0 (bitvector 64)))	; Register: R6
                     (REG (bv 0 (bitvector 64)))	; Register: R7
                     (REG (bv 0 (bitvector 64)))	; Register: R8
                     (REG (bv 0 (bitvector 64)))	; Register: R9
                     (REG (bv 0 (bitvector 64)))	; Register: R10
                     (REG (bv 17617937755644392703 (bitvector 64)))	; Register: R11
                     (REG (bv 0 (bitvector 64)))	; Register: R12
                     (REG (bv 0 (bitvector 64)))	; Register: R13
                     (REG (bv 0 (bitvector 64)))	; Register: R14
                     (REG (bv 0 (bitvector 64)))	; Register: R15
                     (REG (bv 0 (bitvector 64)))	; Register: R16
                     (REG (bv 0 (bitvector 64)))	; Register: R17
                     (REG (bv 828806320214924473 (bitvector 64)))	; Register: R18
                     (REG (bv 0 (bitvector 64)))	; Register: R19
                     (REG (bv 0 (bitvector 64)))	; Register: R20
                     (REG (bv 0 (bitvector 64)))	; Register: R21
                     (REG (bv 0 (bitvector 64)))	; Register: R22
                     (REG (bv 0 (bitvector 64)))	; Register: R23
                     (REG (bv 0 (bitvector 64)))	; Register: R24
                     (REG (bv 0 (bitvector 64)))	; Register: R25
                     (REG (bv 0 (bitvector 64)))	; Register: R26
                     (REG (bv 0 (bitvector 64)))	; Register: R27
                     (REG (bv 72092778410053882 (bitvector 64)))	; Register: R28
                     (REG (bv 0 (bitvector 64)))	; Register: R29
                     (REG (bv 0 (bitvector 64)))	; Register: R30
                     (REG (bv 4194304 (bitvector 64)))	; Register: ip
                     )

	                  ; Memory
                    (vector-immutable
                     )

	                  ; Instruction Address
                    (bv 4194304 (bitvector 64))

	                  ; Operands
                    (vector-immutable
                     (OPERAND (bv 0 (bitvector 64)))
                     (OPERAND (bv 0 (bitvector 64)))
                     (OPERAND (bv 0 (bitvector 64)))
                     (OPERAND (bv 0 (bitvector 64)))
                     )
))

; Instruction: and     x29, x22, x18
(define p121-r0_1 (make-run	 ; Registers
	                  (vector-immutable
                     (REG (bv 0 (bitvector 8)))	; Register: ProcState_C
                     (REG (bv 0 (bitvector 8)))	; Register: ProcState_N
                     (REG (bv 0 (bitvector 8)))	; Register: ProcState_V
                     (REG (bv 0 (bitvector 8)))	; Register: ProcState_Z
                     (REG (bv 0 (bitvector 64)))	; Register: SP_EL0
                     (REG (bv 0 (bitvector 64)))	; Register: R0
                     (REG (bv 0 (bitvector 64)))	; Register: R1
                     (REG (bv 0 (bitvector 64)))	; Register: R2
                     (REG (bv 18374651297449127670 (bitvector 64)))	; Register: R3
                     (REG (bv 0 (bitvector 64)))	; Register: R4
                     (REG (bv 0 (bitvector 64)))	; Register: R5
                     (REG (bv 0 (bitvector 64)))	; Register: R6
                     (REG (bv 0 (bitvector 64)))	; Register: R7
                     (REG (bv 0 (bitvector 64)))	; Register: R8
                     (REG (bv 0 (bitvector 64)))	; Register: R9
                     (REG (bv 0 (bitvector 64)))	; Register: R10
                     (REG (bv 17617937755644392703 (bitvector 64)))	; Register: R11
                     (REG (bv 0 (bitvector 64)))	; Register: R12
                     (REG (bv 0 (bitvector 64)))	; Register: R13
                     (REG (bv 0 (bitvector 64)))	; Register: R14
                     (REG (bv 0 (bitvector 64)))	; Register: R15
                     (REG (bv 0 (bitvector 64)))	; Register: R16
                     (REG (bv 0 (bitvector 64)))	; Register: R17
                     (REG (bv 828806320214924473 (bitvector 64)))	; Register: R18
                     (REG (bv 0 (bitvector 64)))	; Register: R19
                     (REG (bv 0 (bitvector 64)))	; Register: R20
                     (REG (bv 0 (bitvector 64)))	; Register: R21
                     (REG (bv 0 (bitvector 64)))	; Register: R22
                     (REG (bv 0 (bitvector 64)))	; Register: R23
                     (REG (bv 0 (bitvector 64)))	; Register: R24
                     (REG (bv 0 (bitvector 64)))	; Register: R25
                     (REG (bv 0 (bitvector 64)))	; Register: R26
                     (REG (bv 0 (bitvector 64)))	; Register: R27
                     (REG (bv 72092778410053882 (bitvector 64)))	; Register: R28
                     (REG (bv 0 (bitvector 64)))	; Register: R29
                     (REG (bv 0 (bitvector 64)))	; Register: R30
                     (REG (bv 4194308 (bitvector 64)))	; Register: ip
                     )

	                  ; Memory
                    (vector-immutable
                     )

	                  ; Instruction Address
                    (bv 4194308 (bitvector 64))

	                  ; Operands
                    (vector-immutable
                     (OPERAND (bv 0 (bitvector 64)))
                     (OPERAND (bv 828806320214924473 (bitvector 64)))
                     (OPERAND (bv 0 (bitvector 64)))
                     (OPERAND (bv 0 (bitvector 64)))
                     )
))

; Instruction: add     x8, x3, x6
(define p121-r0_2 (make-run	 ; Registers
	                  (vector-immutable
                     (REG (bv 0 (bitvector 8)))	; Register: ProcState_C
                     (REG (bv 0 (bitvector 8)))	; Register: ProcState_N
                     (REG (bv 0 (bitvector 8)))	; Register: ProcState_V
                     (REG (bv 0 (bitvector 8)))	; Register: ProcState_Z
                     (REG (bv 0 (bitvector 64)))	; Register: SP_EL0
                     (REG (bv 0 (bitvector 64)))	; Register: R0
                     (REG (bv 0 (bitvector 64)))	; Register: R1
                     (REG (bv 0 (bitvector 64)))	; Register: R2
                     (REG (bv 18374651297449127670 (bitvector 64)))	; Register: R3
                     (REG (bv 0 (bitvector 64)))	; Register: R4
                     (REG (bv 0 (bitvector 64)))	; Register: R5
                     (REG (bv 0 (bitvector 64)))	; Register: R6
                     (REG (bv 0 (bitvector 64)))	; Register: R7
                     (REG (bv 0 (bitvector 64)))	; Register: R8
                     (REG (bv 0 (bitvector 64)))	; Register: R9
                     (REG (bv 0 (bitvector 64)))	; Register: R10
                     (REG (bv 17617937755644392703 (bitvector 64)))	; Register: R11
                     (REG (bv 0 (bitvector 64)))	; Register: R12
                     (REG (bv 0 (bitvector 64)))	; Register: R13
                     (REG (bv 0 (bitvector 64)))	; Register: R14
                     (REG (bv 0 (bitvector 64)))	; Register: R15
                     (REG (bv 0 (bitvector 64)))	; Register: R16
                     (REG (bv 0 (bitvector 64)))	; Register: R17
                     (REG (bv 828806320214924473 (bitvector 64)))	; Register: R18
                     (REG (bv 0 (bitvector 64)))	; Register: R19
                     (REG (bv 0 (bitvector 64)))	; Register: R20
                     (REG (bv 0 (bitvector 64)))	; Register: R21
                     (REG (bv 0 (bitvector 64)))	; Register: R22
                     (REG (bv 0 (bitvector 64)))	; Register: R23
                     (REG (bv 0 (bitvector 64)))	; Register: R24
                     (REG (bv 0 (bitvector 64)))	; Register: R25
                     (REG (bv 0 (bitvector 64)))	; Register: R26
                     (REG (bv 0 (bitvector 64)))	; Register: R27
                     (REG (bv 72092778410053882 (bitvector 64)))	; Register: R28
                     (REG (bv 0 (bitvector 64)))	; Register: R29
                     (REG (bv 0 (bitvector 64)))	; Register: R30
                     (REG (bv 4194312 (bitvector 64)))	; Register: ip
                     )

	                  ; Memory
                    (vector-immutable
                     )

	                  ; Instruction Address
                    (bv 4194312 (bitvector 64))

	                  ; Operands
                    (vector-immutable
                     (OPERAND (bv 0 (bitvector 64)))
                     (OPERAND (bv 18374651297449127670 (bitvector 64)))
                     (OPERAND (bv 0 (bitvector 64)))
                     (OPERAND (bv 18374651297449127670 (bitvector 64)))
                     )
))

; Instruction: cmp     x4, x16
(define p121-r0_3 (make-run	 ; Registers
	                  (vector-immutable
                     (REG (bv 0 (bitvector 8)))	; Register: ProcState_C
                     (REG (bv 0 (bitvector 8)))	; Register: ProcState_N
                     (REG (bv 0 (bitvector 8)))	; Register: ProcState_V
                     (REG (bv 0 (bitvector 8)))	; Register: ProcState_Z
                     (REG (bv 0 (bitvector 64)))	; Register: SP_EL0
                     (REG (bv 0 (bitvector 64)))	; Register: R0
                     (REG (bv 0 (bitvector 64)))	; Register: R1
                     (REG (bv 0 (bitvector 64)))	; Register: R2
                     (REG (bv 18374651297449127670 (bitvector 64)))	; Register: R3
                     (REG (bv 0 (bitvector 64)))	; Register: R4
                     (REG (bv 0 (bitvector 64)))	; Register: R5
                     (REG (bv 0 (bitvector 64)))	; Register: R6
                     (REG (bv 0 (bitvector 64)))	; Register: R7
                     (REG (bv 18374651297449127670 (bitvector 64)))	; Register: R8
                     (REG (bv 0 (bitvector 64)))	; Register: R9
                     (REG (bv 0 (bitvector 64)))	; Register: R10
                     (REG (bv 17617937755644392703 (bitvector 64)))	; Register: R11
                     (REG (bv 0 (bitvector 64)))	; Register: R12
                     (REG (bv 0 (bitvector 64)))	; Register: R13
                     (REG (bv 0 (bitvector 64)))	; Register: R14
                     (REG (bv 0 (bitvector 64)))	; Register: R15
                     (REG (bv 0 (bitvector 64)))	; Register: R16
                     (REG (bv 0 (bitvector 64)))	; Register: R17
                     (REG (bv 828806320214924473 (bitvector 64)))	; Register: R18
                     (REG (bv 0 (bitvector 64)))	; Register: R19
                     (REG (bv 0 (bitvector 64)))	; Register: R20
                     (REG (bv 0 (bitvector 64)))	; Register: R21
                     (REG (bv 0 (bitvector 64)))	; Register: R22
                     (REG (bv 0 (bitvector 64)))	; Register: R23
                     (REG (bv 0 (bitvector 64)))	; Register: R24
                     (REG (bv 0 (bitvector 64)))	; Register: R25
                     (REG (bv 0 (bitvector 64)))	; Register: R26
                     (REG (bv 0 (bitvector 64)))	; Register: R27
                     (REG (bv 72092778410053882 (bitvector 64)))	; Register: R28
                     (REG (bv 0 (bitvector 64)))	; Register: R29
                     (REG (bv 0 (bitvector 64)))	; Register: R30
                     (REG (bv 4194316 (bitvector 64)))	; Register: ip
                     )

	                  ; Memory
                    (vector-immutable
                     )

	                  ; Instruction Address
                    (bv 4194316 (bitvector 64))

	                  ; Operands
                    (vector-immutable
                     (OPERAND (bv 0 (bitvector 8)))
                     (OPERAND (bv 0 (bitvector 8)))
                     (OPERAND (bv 0 (bitvector 8)))
                     (OPERAND (bv 0 (bitvector 8)))
                     (OPERAND (bv 0 (bitvector 64)))
                     (OPERAND (bv 0 (bitvector 64)))
                     )
))

; Instruction: b.ne    #0x400014
(define p121-r0_4 (make-run	 ; Registers
	                  (vector-immutable
                     (REG (bv 1 (bitvector 8)))	; Register: ProcState_C
                     (REG (bv 0 (bitvector 8)))	; Register: ProcState_N
                     (REG (bv 0 (bitvector 8)))	; Register: ProcState_V
                     (REG (bv 1 (bitvector 8)))	; Register: ProcState_Z
                     (REG (bv 0 (bitvector 64)))	; Register: SP_EL0
                     (REG (bv 0 (bitvector 64)))	; Register: R0
                     (REG (bv 0 (bitvector 64)))	; Register: R1
                     (REG (bv 0 (bitvector 64)))	; Register: R2
                     (REG (bv 18374651297449127670 (bitvector 64)))	; Register: R3
                     (REG (bv 0 (bitvector 64)))	; Register: R4
                     (REG (bv 0 (bitvector 64)))	; Register: R5
                     (REG (bv 0 (bitvector 64)))	; Register: R6
                     (REG (bv 0 (bitvector 64)))	; Register: R7
                     (REG (bv 18374651297449127670 (bitvector 64)))	; Register: R8
                     (REG (bv 0 (bitvector 64)))	; Register: R9
                     (REG (bv 0 (bitvector 64)))	; Register: R10
                     (REG (bv 17617937755644392703 (bitvector 64)))	; Register: R11
                     (REG (bv 0 (bitvector 64)))	; Register: R12
                     (REG (bv 0 (bitvector 64)))	; Register: R13
                     (REG (bv 0 (bitvector 64)))	; Register: R14
                     (REG (bv 0 (bitvector 64)))	; Register: R15
                     (REG (bv 0 (bitvector 64)))	; Register: R16
                     (REG (bv 0 (bitvector 64)))	; Register: R17
                     (REG (bv 828806320214924473 (bitvector 64)))	; Register: R18
                     (REG (bv 0 (bitvector 64)))	; Register: R19
                     (REG (bv 0 (bitvector 64)))	; Register: R20
                     (REG (bv 0 (bitvector 64)))	; Register: R21
                     (REG (bv 0 (bitvector 64)))	; Register: R22
                     (REG (bv 0 (bitvector 64)))	; Register: R23
                     (REG (bv 0 (bitvector 64)))	; Register: R24
                     (REG (bv 0 (bitvector 64)))	; Register: R25
                     (REG (bv 0 (bitvector 64)))	; Register: R26
                     (REG (bv 0 (bitvector 64)))	; Register: R27
                     (REG (bv 72092778410053882 (bitvector 64)))	; Register: R28
                     (REG (bv 0 (bitvector 64)))	; Register: R29
                     (REG (bv 0 (bitvector 64)))	; Register: R30
                     (REG (bv 4194320 (bitvector 64)))	; Register: ip
                     )

	                  ; Memory
                    (vector-immutable
                     )

	                  ; Instruction Address
                    (bv 4194320 (bitvector 64))

	                  ; Operands
                    (vector-immutable
                     )
))

; Instruction: str     x0, [x28, x3]
(define p121-r0_5 (make-run	 ; Registers
	                  (vector-immutable
                     (REG (bv 1 (bitvector 8)))	; Register: ProcState_C
                     (REG (bv 0 (bitvector 8)))	; Register: ProcState_N
                     (REG (bv 0 (bitvector 8)))	; Register: ProcState_V
                     (REG (bv 1 (bitvector 8)))	; Register: ProcState_Z
                     (REG (bv 0 (bitvector 64)))	; Register: SP_EL0
                     (REG (bv 0 (bitvector 64)))	; Register: R0
                     (REG (bv 0 (bitvector 64)))	; Register: R1
                     (REG (bv 0 (bitvector 64)))	; Register: R2
                     (REG (bv 18374651297449127670 (bitvector 64)))	; Register: R3
                     (REG (bv 0 (bitvector 64)))	; Register: R4
                     (REG (bv 0 (bitvector 64)))	; Register: R5
                     (REG (bv 0 (bitvector 64)))	; Register: R6
                     (REG (bv 0 (bitvector 64)))	; Register: R7
                     (REG (bv 18374651297449127670 (bitvector 64)))	; Register: R8
                     (REG (bv 0 (bitvector 64)))	; Register: R9
                     (REG (bv 0 (bitvector 64)))	; Register: R10
                     (REG (bv 17617937755644392703 (bitvector 64)))	; Register: R11
                     (REG (bv 0 (bitvector 64)))	; Register: R12
                     (REG (bv 0 (bitvector 64)))	; Register: R13
                     (REG (bv 0 (bitvector 64)))	; Register: R14
                     (REG (bv 0 (bitvector 64)))	; Register: R15
                     (REG (bv 0 (bitvector 64)))	; Register: R16
                     (REG (bv 0 (bitvector 64)))	; Register: R17
                     (REG (bv 828806320214924473 (bitvector 64)))	; Register: R18
                     (REG (bv 0 (bitvector 64)))	; Register: R19
                     (REG (bv 0 (bitvector 64)))	; Register: R20
                     (REG (bv 0 (bitvector 64)))	; Register: R21
                     (REG (bv 0 (bitvector 64)))	; Register: R22
                     (REG (bv 0 (bitvector 64)))	; Register: R23
                     (REG (bv 0 (bitvector 64)))	; Register: R24
                     (REG (bv 0 (bitvector 64)))	; Register: R25
                     (REG (bv 0 (bitvector 64)))	; Register: R26
                     (REG (bv 0 (bitvector 64)))	; Register: R27
                     (REG (bv 72092778410053882 (bitvector 64)))	; Register: R28
                     (REG (bv 0 (bitvector 64)))	; Register: R29
                     (REG (bv 0 (bitvector 64)))	; Register: R30
                     (REG (bv 4194324 (bitvector 64)))	; Register: ip
                     )

	                  ; Memory
                    (vector-immutable
                     )

	                  ; Instruction Address
                    (bv 4194324 (bitvector 64))

	                  ; Operands
                    (vector-immutable
                     (OPERAND (bv 0 (bitvector 64)))
                     (OPERAND (bv 2149629936 (bitvector 64)))
                     )
))

; Instruction: nop     
(define p121-r0_6 (make-run	 ; Registers
	                  (vector-immutable
                     (REG (bv 1 (bitvector 8)))	; Register: ProcState_C
                     (REG (bv 0 (bitvector 8)))	; Register: ProcState_N
                     (REG (bv 0 (bitvector 8)))	; Register: ProcState_V
                     (REG (bv 1 (bitvector 8)))	; Register: ProcState_Z
                     (REG (bv 0 (bitvector 64)))	; Register: SP_EL0
                     (REG (bv 0 (bitvector 64)))	; Register: R0
                     (REG (bv 0 (bitvector 64)))	; Register: R1
                     (REG (bv 0 (bitvector 64)))	; Register: R2
                     (REG (bv 18374651297449127670 (bitvector 64)))	; Register: R3
                     (REG (bv 0 (bitvector 64)))	; Register: R4
                     (REG (bv 0 (bitvector 64)))	; Register: R5
                     (REG (bv 0 (bitvector 64)))	; Register: R6
                     (REG (bv 0 (bitvector 64)))	; Register: R7
                     (REG (bv 18374651297449127670 (bitvector 64)))	; Register: R8
                     (REG (bv 0 (bitvector 64)))	; Register: R9
                     (REG (bv 0 (bitvector 64)))	; Register: R10
                     (REG (bv 17617937755644392703 (bitvector 64)))	; Register: R11
                     (REG (bv 0 (bitvector 64)))	; Register: R12
                     (REG (bv 0 (bitvector 64)))	; Register: R13
                     (REG (bv 0 (bitvector 64)))	; Register: R14
                     (REG (bv 0 (bitvector 64)))	; Register: R15
                     (REG (bv 0 (bitvector 64)))	; Register: R16
                     (REG (bv 0 (bitvector 64)))	; Register: R17
                     (REG (bv 828806320214924473 (bitvector 64)))	; Register: R18
                     (REG (bv 0 (bitvector 64)))	; Register: R19
                     (REG (bv 0 (bitvector 64)))	; Register: R20
                     (REG (bv 0 (bitvector 64)))	; Register: R21
                     (REG (bv 0 (bitvector 64)))	; Register: R22
                     (REG (bv 0 (bitvector 64)))	; Register: R23
                     (REG (bv 0 (bitvector 64)))	; Register: R24
                     (REG (bv 0 (bitvector 64)))	; Register: R25
                     (REG (bv 0 (bitvector 64)))	; Register: R26
                     (REG (bv 0 (bitvector 64)))	; Register: R27
                     (REG (bv 72092778410053882 (bitvector 64)))	; Register: R28
                     (REG (bv 0 (bitvector 64)))	; Register: R29
                     (REG (bv 0 (bitvector 64)))	; Register: R30
                     (REG (bv 4194328 (bitvector 64)))	; Register: ip
                     )

	                  ; Memory
                    (vector-immutable
                     )

	                  ; Instruction Address
                    (bv 4194328 (bitvector 64))

	                  ; Operands
                    (vector-immutable
                     )
))

; Instruction: sub     x12, x22, x0
(define p121-r0_7 (make-run	 ; Registers
	                  (vector-immutable
                     (REG (bv 1 (bitvector 8)))	; Register: ProcState_C
                     (REG (bv 0 (bitvector 8)))	; Register: ProcState_N
                     (REG (bv 0 (bitvector 8)))	; Register: ProcState_V
                     (REG (bv 1 (bitvector 8)))	; Register: ProcState_Z
                     (REG (bv 0 (bitvector 64)))	; Register: SP_EL0
                     (REG (bv 0 (bitvector 64)))	; Register: R0
                     (REG (bv 0 (bitvector 64)))	; Register: R1
                     (REG (bv 0 (bitvector 64)))	; Register: R2
                     (REG (bv 18374651297449127670 (bitvector 64)))	; Register: R3
                     (REG (bv 0 (bitvector 64)))	; Register: R4
                     (REG (bv 0 (bitvector 64)))	; Register: R5
                     (REG (bv 0 (bitvector 64)))	; Register: R6
                     (REG (bv 0 (bitvector 64)))	; Register: R7
                     (REG (bv 18374651297449127670 (bitvector 64)))	; Register: R8
                     (REG (bv 0 (bitvector 64)))	; Register: R9
                     (REG (bv 0 (bitvector 64)))	; Register: R10
                     (REG (bv 17617937755644392703 (bitvector 64)))	; Register: R11
                     (REG (bv 0 (bitvector 64)))	; Register: R12
                     (REG (bv 0 (bitvector 64)))	; Register: R13
                     (REG (bv 0 (bitvector 64)))	; Register: R14
                     (REG (bv 0 (bitvector 64)))	; Register: R15
                     (REG (bv 0 (bitvector 64)))	; Register: R16
                     (REG (bv 0 (bitvector 64)))	; Register: R17
                     (REG (bv 828806320214924473 (bitvector 64)))	; Register: R18
                     (REG (bv 0 (bitvector 64)))	; Register: R19
                     (REG (bv 0 (bitvector 64)))	; Register: R20
                     (REG (bv 0 (bitvector 64)))	; Register: R21
                     (REG (bv 0 (bitvector 64)))	; Register: R22
                     (REG (bv 0 (bitvector 64)))	; Register: R23
                     (REG (bv 0 (bitvector 64)))	; Register: R24
                     (REG (bv 0 (bitvector 64)))	; Register: R25
                     (REG (bv 0 (bitvector 64)))	; Register: R26
                     (REG (bv 0 (bitvector 64)))	; Register: R27
                     (REG (bv 72092778410053882 (bitvector 64)))	; Register: R28
                     (REG (bv 0 (bitvector 64)))	; Register: R29
                     (REG (bv 0 (bitvector 64)))	; Register: R30
                     (REG (bv 4194332 (bitvector 64)))	; Register: ip
                     )

	                  ; Memory
                    (vector-immutable
                     )

	                  ; Instruction Address
                    (bv 4194332 (bitvector 64))

	                  ; Operands
                    (vector-immutable
                     (OPERAND (bv 0 (bitvector 64)))
                     (OPERAND (bv 0 (bitvector 64)))
                     (OPERAND (bv 0 (bitvector 64)))
                     (OPERAND (bv 0 (bitvector 64)))
                     )
))

; Instruction: and     x25, x0, x14
(define p121-r0_8 (make-run	 ; Registers
	                  (vector-immutable
                     (REG (bv 1 (bitvector 8)))	; Register: ProcState_C
                     (REG (bv 0 (bitvector 8)))	; Register: ProcState_N
                     (REG (bv 0 (bitvector 8)))	; Register: ProcState_V
                     (REG (bv 1 (bitvector 8)))	; Register: ProcState_Z
                     (REG (bv 0 (bitvector 64)))	; Register: SP_EL0
                     (REG (bv 0 (bitvector 64)))	; Register: R0
                     (REG (bv 0 (bitvector 64)))	; Register: R1
                     (REG (bv 0 (bitvector 64)))	; Register: R2
                     (REG (bv 18374651297449127670 (bitvector 64)))	; Register: R3
                     (REG (bv 0 (bitvector 64)))	; Register: R4
                     (REG (bv 0 (bitvector 64)))	; Register: R5
                     (REG (bv 0 (bitvector 64)))	; Register: R6
                     (REG (bv 0 (bitvector 64)))	; Register: R7
                     (REG (bv 18374651297449127670 (bitvector 64)))	; Register: R8
                     (REG (bv 0 (bitvector 64)))	; Register: R9
                     (REG (bv 0 (bitvector 64)))	; Register: R10
                     (REG (bv 17617937755644392703 (bitvector 64)))	; Register: R11
                     (REG (bv 0 (bitvector 64)))	; Register: R12
                     (REG (bv 0 (bitvector 64)))	; Register: R13
                     (REG (bv 0 (bitvector 64)))	; Register: R14
                     (REG (bv 0 (bitvector 64)))	; Register: R15
                     (REG (bv 0 (bitvector 64)))	; Register: R16
                     (REG (bv 0 (bitvector 64)))	; Register: R17
                     (REG (bv 828806320214924473 (bitvector 64)))	; Register: R18
                     (REG (bv 0 (bitvector 64)))	; Register: R19
                     (REG (bv 0 (bitvector 64)))	; Register: R20
                     (REG (bv 0 (bitvector 64)))	; Register: R21
                     (REG (bv 0 (bitvector 64)))	; Register: R22
                     (REG (bv 0 (bitvector 64)))	; Register: R23
                     (REG (bv 0 (bitvector 64)))	; Register: R24
                     (REG (bv 0 (bitvector 64)))	; Register: R25
                     (REG (bv 0 (bitvector 64)))	; Register: R26
                     (REG (bv 0 (bitvector 64)))	; Register: R27
                     (REG (bv 72092778410053882 (bitvector 64)))	; Register: R28
                     (REG (bv 0 (bitvector 64)))	; Register: R29
                     (REG (bv 0 (bitvector 64)))	; Register: R30
                     (REG (bv 4194336 (bitvector 64)))	; Register: ip
                     )

	                  ; Memory
                    (vector-immutable
                     )

	                  ; Instruction Address
                    (bv 4194336 (bitvector 64))

	                  ; Operands
                    (vector-immutable
                     (OPERAND (bv 0 (bitvector 64)))
                     (OPERAND (bv 0 (bitvector 64)))
                     (OPERAND (bv 0 (bitvector 64)))
                     (OPERAND (bv 0 (bitvector 64)))
                     )
))

; Instruction: and     x17, x19, x22
(define p121-r0_9 (make-run	 ; Registers
	                  (vector-immutable
                     (REG (bv 1 (bitvector 8)))	; Register: ProcState_C
                     (REG (bv 0 (bitvector 8)))	; Register: ProcState_N
                     (REG (bv 0 (bitvector 8)))	; Register: ProcState_V
                     (REG (bv 1 (bitvector 8)))	; Register: ProcState_Z
                     (REG (bv 0 (bitvector 64)))	; Register: SP_EL0
                     (REG (bv 0 (bitvector 64)))	; Register: R0
                     (REG (bv 0 (bitvector 64)))	; Register: R1
                     (REG (bv 0 (bitvector 64)))	; Register: R2
                     (REG (bv 18374651297449127670 (bitvector 64)))	; Register: R3
                     (REG (bv 0 (bitvector 64)))	; Register: R4
                     (REG (bv 0 (bitvector 64)))	; Register: R5
                     (REG (bv 0 (bitvector 64)))	; Register: R6
                     (REG (bv 0 (bitvector 64)))	; Register: R7
                     (REG (bv 18374651297449127670 (bitvector 64)))	; Register: R8
                     (REG (bv 0 (bitvector 64)))	; Register: R9
                     (REG (bv 0 (bitvector 64)))	; Register: R10
                     (REG (bv 17617937755644392703 (bitvector 64)))	; Register: R11
                     (REG (bv 0 (bitvector 64)))	; Register: R12
                     (REG (bv 0 (bitvector 64)))	; Register: R13
                     (REG (bv 0 (bitvector 64)))	; Register: R14
                     (REG (bv 0 (bitvector 64)))	; Register: R15
                     (REG (bv 0 (bitvector 64)))	; Register: R16
                     (REG (bv 0 (bitvector 64)))	; Register: R17
                     (REG (bv 828806320214924473 (bitvector 64)))	; Register: R18
                     (REG (bv 0 (bitvector 64)))	; Register: R19
                     (REG (bv 0 (bitvector 64)))	; Register: R20
                     (REG (bv 0 (bitvector 64)))	; Register: R21
                     (REG (bv 0 (bitvector 64)))	; Register: R22
                     (REG (bv 0 (bitvector 64)))	; Register: R23
                     (REG (bv 0 (bitvector 64)))	; Register: R24
                     (REG (bv 0 (bitvector 64)))	; Register: R25
                     (REG (bv 0 (bitvector 64)))	; Register: R26
                     (REG (bv 0 (bitvector 64)))	; Register: R27
                     (REG (bv 72092778410053882 (bitvector 64)))	; Register: R28
                     (REG (bv 0 (bitvector 64)))	; Register: R29
                     (REG (bv 0 (bitvector 64)))	; Register: R30
                     (REG (bv 4194340 (bitvector 64)))	; Register: ip
                     )

	                  ; Memory
                    (vector-immutable
                     )

	                  ; Instruction Address
                    (bv 4194340 (bitvector 64))

	                  ; Operands
                    (vector-immutable
                     (OPERAND (bv 0 (bitvector 64)))
                     (OPERAND (bv 0 (bitvector 64)))
                     (OPERAND (bv 0 (bitvector 64)))
                     (OPERAND (bv 0 (bitvector 64)))
                     )
))

; Instruction: ldr     x10, [x11, x18]
(define p121-r0_10 (make-run	 ; Registers
	                   (vector-immutable
                      (REG (bv 1 (bitvector 8)))	; Register: ProcState_C
                      (REG (bv 0 (bitvector 8)))	; Register: ProcState_N
                      (REG (bv 0 (bitvector 8)))	; Register: ProcState_V
                      (REG (bv 1 (bitvector 8)))	; Register: ProcState_Z
                      (REG (bv 0 (bitvector 64)))	; Register: SP_EL0
                      (REG (bv 0 (bitvector 64)))	; Register: R0
                      (REG (bv 0 (bitvector 64)))	; Register: R1
                      (REG (bv 0 (bitvector 64)))	; Register: R2
                      (REG (bv 18374651297449127670 (bitvector 64)))	; Register: R3
                      (REG (bv 0 (bitvector 64)))	; Register: R4
                      (REG (bv 0 (bitvector 64)))	; Register: R5
                      (REG (bv 0 (bitvector 64)))	; Register: R6
                      (REG (bv 0 (bitvector 64)))	; Register: R7
                      (REG (bv 18374651297449127670 (bitvector 64)))	; Register: R8
                      (REG (bv 0 (bitvector 64)))	; Register: R9
                      (REG (bv 0 (bitvector 64)))	; Register: R10
                      (REG (bv 17617937755644392703 (bitvector 64)))	; Register: R11
                      (REG (bv 0 (bitvector 64)))	; Register: R12
                      (REG (bv 0 (bitvector 64)))	; Register: R13
                      (REG (bv 0 (bitvector 64)))	; Register: R14
                      (REG (bv 0 (bitvector 64)))	; Register: R15
                      (REG (bv 0 (bitvector 64)))	; Register: R16
                      (REG (bv 0 (bitvector 64)))	; Register: R17
                      (REG (bv 828806320214924473 (bitvector 64)))	; Register: R18
                      (REG (bv 0 (bitvector 64)))	; Register: R19
                      (REG (bv 0 (bitvector 64)))	; Register: R20
                      (REG (bv 0 (bitvector 64)))	; Register: R21
                      (REG (bv 0 (bitvector 64)))	; Register: R22
                      (REG (bv 0 (bitvector 64)))	; Register: R23
                      (REG (bv 0 (bitvector 64)))	; Register: R24
                      (REG (bv 0 (bitvector 64)))	; Register: R25
                      (REG (bv 0 (bitvector 64)))	; Register: R26
                      (REG (bv 0 (bitvector 64)))	; Register: R27
                      (REG (bv 72092778410053882 (bitvector 64)))	; Register: R28
                      (REG (bv 0 (bitvector 64)))	; Register: R29
                      (REG (bv 0 (bitvector 64)))	; Register: R30
                      (REG (bv 4194344 (bitvector 64)))	; Register: ip
                      )

	                   ; Memory
                     (vector-immutable
                      )

	                   ; Instruction Address
                     (bv 4194344 (bitvector 64))

	                   ; Operands
                     (vector-immutable
                      (OPERAND (bv 0 (bitvector 64)))
                      (OPERAND (bv 2149765560 (bitvector 64)))
                      (OPERAND (bv 0 (bitvector 64)))
                      )
))

(define p121-r0 (list p121-r0_0 p121-r0_1 p121-r0_2 p121-r0_3 p121-r0_4 p121-r0_5 p121-r0_6 p121-r0_7 p121-r0_8 p121-r0_9 p121-r0_10))


; Instruction: add     x29, x2, x25
(define p121-r1_0 (make-run	 ; Registers
	                  (vector-immutable
                     (REG (bv 0 (bitvector 8)))	; Register: ProcState_C
                     (REG (bv 0 (bitvector 8)))	; Register: ProcState_N
                     (REG (bv 0 (bitvector 8)))	; Register: ProcState_V
                     (REG (bv 0 (bitvector 8)))	; Register: ProcState_Z
                     (REG (bv 0 (bitvector 64)))	; Register: SP_EL0
                     (REG (bv 0 (bitvector 64)))	; Register: R0
                     (REG (bv 0 (bitvector 64)))	; Register: R1
                     (REG (bv 0 (bitvector 64)))	; Register: R2
                     (REG (bv 18374650214615460208 (bitvector 64)))	; Register: R3
                     (REG (bv 0 (bitvector 64)))	; Register: R4
                     (REG (bv 0 (bitvector 64)))	; Register: R5
                     (REG (bv 0 (bitvector 64)))	; Register: R6
                     (REG (bv 0 (bitvector 64)))	; Register: R7
                     (REG (bv 0 (bitvector 64)))	; Register: R8
                     (REG (bv 0 (bitvector 64)))	; Register: R9
                     (REG (bv 0 (bitvector 64)))	; Register: R10
                     (REG (bv 8644518764699043981 (bitvector 64)))	; Register: R11
                     (REG (bv 0 (bitvector 64)))	; Register: R12
                     (REG (bv 0 (bitvector 64)))	; Register: R13
                     (REG (bv 0 (bitvector 64)))	; Register: R14
                     (REG (bv 0 (bitvector 64)))	; Register: R15
                     (REG (bv 0 (bitvector 64)))	; Register: R16
                     (REG (bv 0 (bitvector 64)))	; Register: R17
                     (REG (bv 9802225311160273147 (bitvector 64)))	; Register: R18
                     (REG (bv 0 (bitvector 64)))	; Register: R19
                     (REG (bv 0 (bitvector 64)))	; Register: R20
                     (REG (bv 0 (bitvector 64)))	; Register: R21
                     (REG (bv 0 (bitvector 64)))	; Register: R22
                     (REG (bv 0 (bitvector 64)))	; Register: R23
                     (REG (bv 0 (bitvector 64)))	; Register: R24
                     (REG (bv 0 (bitvector 64)))	; Register: R25
                     (REG (bv 0 (bitvector 64)))	; Register: R26
                     (REG (bv 0 (bitvector 64)))	; Register: R27
                     (REG (bv 72093861243721352 (bitvector 64)))	; Register: R28
                     (REG (bv 0 (bitvector 64)))	; Register: R29
                     (REG (bv 0 (bitvector 64)))	; Register: R30
                     (REG (bv 4194304 (bitvector 64)))	; Register: ip
                     )

	                  ; Memory
                    (vector-immutable
                     )

	                  ; Instruction Address
                    (bv 4194304 (bitvector 64))

	                  ; Operands
                    (vector-immutable
                     (OPERAND (bv 0 (bitvector 64)))
                     (OPERAND (bv 0 (bitvector 64)))
                     (OPERAND (bv 0 (bitvector 64)))
                     (OPERAND (bv 0 (bitvector 64)))
                     )
))

; Instruction: and     x29, x22, x18
(define p121-r1_1 (make-run	 ; Registers
	                  (vector-immutable
                     (REG (bv 0 (bitvector 8)))	; Register: ProcState_C
                     (REG (bv 0 (bitvector 8)))	; Register: ProcState_N
                     (REG (bv 0 (bitvector 8)))	; Register: ProcState_V
                     (REG (bv 0 (bitvector 8)))	; Register: ProcState_Z
                     (REG (bv 0 (bitvector 64)))	; Register: SP_EL0
                     (REG (bv 0 (bitvector 64)))	; Register: R0
                     (REG (bv 0 (bitvector 64)))	; Register: R1
                     (REG (bv 0 (bitvector 64)))	; Register: R2
                     (REG (bv 18374650214615460208 (bitvector 64)))	; Register: R3
                     (REG (bv 0 (bitvector 64)))	; Register: R4
                     (REG (bv 0 (bitvector 64)))	; Register: R5
                     (REG (bv 0 (bitvector 64)))	; Register: R6
                     (REG (bv 0 (bitvector 64)))	; Register: R7
                     (REG (bv 0 (bitvector 64)))	; Register: R8
                     (REG (bv 0 (bitvector 64)))	; Register: R9
                     (REG (bv 0 (bitvector 64)))	; Register: R10
                     (REG (bv 8644518764699043981 (bitvector 64)))	; Register: R11
                     (REG (bv 0 (bitvector 64)))	; Register: R12
                     (REG (bv 0 (bitvector 64)))	; Register: R13
                     (REG (bv 0 (bitvector 64)))	; Register: R14
                     (REG (bv 0 (bitvector 64)))	; Register: R15
                     (REG (bv 0 (bitvector 64)))	; Register: R16
                     (REG (bv 0 (bitvector 64)))	; Register: R17
                     (REG (bv 9802225311160273147 (bitvector 64)))	; Register: R18
                     (REG (bv 0 (bitvector 64)))	; Register: R19
                     (REG (bv 0 (bitvector 64)))	; Register: R20
                     (REG (bv 0 (bitvector 64)))	; Register: R21
                     (REG (bv 0 (bitvector 64)))	; Register: R22
                     (REG (bv 0 (bitvector 64)))	; Register: R23
                     (REG (bv 0 (bitvector 64)))	; Register: R24
                     (REG (bv 0 (bitvector 64)))	; Register: R25
                     (REG (bv 0 (bitvector 64)))	; Register: R26
                     (REG (bv 0 (bitvector 64)))	; Register: R27
                     (REG (bv 72093861243721352 (bitvector 64)))	; Register: R28
                     (REG (bv 0 (bitvector 64)))	; Register: R29
                     (REG (bv 0 (bitvector 64)))	; Register: R30
                     (REG (bv 4194308 (bitvector 64)))	; Register: ip
                     )

	                  ; Memory
                    (vector-immutable
                     )

	                  ; Instruction Address
                    (bv 4194308 (bitvector 64))

	                  ; Operands
                    (vector-immutable
                     (OPERAND (bv 0 (bitvector 64)))
                     (OPERAND (bv 9802225311160273147 (bitvector 64)))
                     (OPERAND (bv 0 (bitvector 64)))
                     (OPERAND (bv 0 (bitvector 64)))
                     )
))

; Instruction: add     x8, x3, x6
(define p121-r1_2 (make-run	 ; Registers
	                  (vector-immutable
                     (REG (bv 0 (bitvector 8)))	; Register: ProcState_C
                     (REG (bv 0 (bitvector 8)))	; Register: ProcState_N
                     (REG (bv 0 (bitvector 8)))	; Register: ProcState_V
                     (REG (bv 0 (bitvector 8)))	; Register: ProcState_Z
                     (REG (bv 0 (bitvector 64)))	; Register: SP_EL0
                     (REG (bv 0 (bitvector 64)))	; Register: R0
                     (REG (bv 0 (bitvector 64)))	; Register: R1
                     (REG (bv 0 (bitvector 64)))	; Register: R2
                     (REG (bv 18374650214615460208 (bitvector 64)))	; Register: R3
                     (REG (bv 0 (bitvector 64)))	; Register: R4
                     (REG (bv 0 (bitvector 64)))	; Register: R5
                     (REG (bv 0 (bitvector 64)))	; Register: R6
                     (REG (bv 0 (bitvector 64)))	; Register: R7
                     (REG (bv 0 (bitvector 64)))	; Register: R8
                     (REG (bv 0 (bitvector 64)))	; Register: R9
                     (REG (bv 0 (bitvector 64)))	; Register: R10
                     (REG (bv 8644518764699043981 (bitvector 64)))	; Register: R11
                     (REG (bv 0 (bitvector 64)))	; Register: R12
                     (REG (bv 0 (bitvector 64)))	; Register: R13
                     (REG (bv 0 (bitvector 64)))	; Register: R14
                     (REG (bv 0 (bitvector 64)))	; Register: R15
                     (REG (bv 0 (bitvector 64)))	; Register: R16
                     (REG (bv 0 (bitvector 64)))	; Register: R17
                     (REG (bv 9802225311160273147 (bitvector 64)))	; Register: R18
                     (REG (bv 0 (bitvector 64)))	; Register: R19
                     (REG (bv 0 (bitvector 64)))	; Register: R20
                     (REG (bv 0 (bitvector 64)))	; Register: R21
                     (REG (bv 0 (bitvector 64)))	; Register: R22
                     (REG (bv 0 (bitvector 64)))	; Register: R23
                     (REG (bv 0 (bitvector 64)))	; Register: R24
                     (REG (bv 0 (bitvector 64)))	; Register: R25
                     (REG (bv 0 (bitvector 64)))	; Register: R26
                     (REG (bv 0 (bitvector 64)))	; Register: R27
                     (REG (bv 72093861243721352 (bitvector 64)))	; Register: R28
                     (REG (bv 0 (bitvector 64)))	; Register: R29
                     (REG (bv 0 (bitvector 64)))	; Register: R30
                     (REG (bv 4194312 (bitvector 64)))	; Register: ip
                     )

	                  ; Memory
                    (vector-immutable
                     )

	                  ; Instruction Address
                    (bv 4194312 (bitvector 64))

	                  ; Operands
                    (vector-immutable
                     (OPERAND (bv 0 (bitvector 64)))
                     (OPERAND (bv 18374650214615460208 (bitvector 64)))
                     (OPERAND (bv 0 (bitvector 64)))
                     (OPERAND (bv 18374650214615460208 (bitvector 64)))
                     )
))

; Instruction: cmp     x4, x16
(define p121-r1_3 (make-run	 ; Registers
	                  (vector-immutable
                     (REG (bv 0 (bitvector 8)))	; Register: ProcState_C
                     (REG (bv 0 (bitvector 8)))	; Register: ProcState_N
                     (REG (bv 0 (bitvector 8)))	; Register: ProcState_V
                     (REG (bv 0 (bitvector 8)))	; Register: ProcState_Z
                     (REG (bv 0 (bitvector 64)))	; Register: SP_EL0
                     (REG (bv 0 (bitvector 64)))	; Register: R0
                     (REG (bv 0 (bitvector 64)))	; Register: R1
                     (REG (bv 0 (bitvector 64)))	; Register: R2
                     (REG (bv 18374650214615460208 (bitvector 64)))	; Register: R3
                     (REG (bv 0 (bitvector 64)))	; Register: R4
                     (REG (bv 0 (bitvector 64)))	; Register: R5
                     (REG (bv 0 (bitvector 64)))	; Register: R6
                     (REG (bv 0 (bitvector 64)))	; Register: R7
                     (REG (bv 18374650214615460208 (bitvector 64)))	; Register: R8
                     (REG (bv 0 (bitvector 64)))	; Register: R9
                     (REG (bv 0 (bitvector 64)))	; Register: R10
                     (REG (bv 8644518764699043981 (bitvector 64)))	; Register: R11
                     (REG (bv 0 (bitvector 64)))	; Register: R12
                     (REG (bv 0 (bitvector 64)))	; Register: R13
                     (REG (bv 0 (bitvector 64)))	; Register: R14
                     (REG (bv 0 (bitvector 64)))	; Register: R15
                     (REG (bv 0 (bitvector 64)))	; Register: R16
                     (REG (bv 0 (bitvector 64)))	; Register: R17
                     (REG (bv 9802225311160273147 (bitvector 64)))	; Register: R18
                     (REG (bv 0 (bitvector 64)))	; Register: R19
                     (REG (bv 0 (bitvector 64)))	; Register: R20
                     (REG (bv 0 (bitvector 64)))	; Register: R21
                     (REG (bv 0 (bitvector 64)))	; Register: R22
                     (REG (bv 0 (bitvector 64)))	; Register: R23
                     (REG (bv 0 (bitvector 64)))	; Register: R24
                     (REG (bv 0 (bitvector 64)))	; Register: R25
                     (REG (bv 0 (bitvector 64)))	; Register: R26
                     (REG (bv 0 (bitvector 64)))	; Register: R27
                     (REG (bv 72093861243721352 (bitvector 64)))	; Register: R28
                     (REG (bv 0 (bitvector 64)))	; Register: R29
                     (REG (bv 0 (bitvector 64)))	; Register: R30
                     (REG (bv 4194316 (bitvector 64)))	; Register: ip
                     )

	                  ; Memory
                    (vector-immutable
                     )

	                  ; Instruction Address
                    (bv 4194316 (bitvector 64))

	                  ; Operands
                    (vector-immutable
                     (OPERAND (bv 0 (bitvector 8)))
                     (OPERAND (bv 0 (bitvector 8)))
                     (OPERAND (bv 0 (bitvector 8)))
                     (OPERAND (bv 0 (bitvector 8)))
                     (OPERAND (bv 0 (bitvector 64)))
                     (OPERAND (bv 0 (bitvector 64)))
                     )
))

; Instruction: b.ne    #0x400014
(define p121-r1_4 (make-run	 ; Registers
	                  (vector-immutable
                     (REG (bv 1 (bitvector 8)))	; Register: ProcState_C
                     (REG (bv 0 (bitvector 8)))	; Register: ProcState_N
                     (REG (bv 0 (bitvector 8)))	; Register: ProcState_V
                     (REG (bv 1 (bitvector 8)))	; Register: ProcState_Z
                     (REG (bv 0 (bitvector 64)))	; Register: SP_EL0
                     (REG (bv 0 (bitvector 64)))	; Register: R0
                     (REG (bv 0 (bitvector 64)))	; Register: R1
                     (REG (bv 0 (bitvector 64)))	; Register: R2
                     (REG (bv 18374650214615460208 (bitvector 64)))	; Register: R3
                     (REG (bv 0 (bitvector 64)))	; Register: R4
                     (REG (bv 0 (bitvector 64)))	; Register: R5
                     (REG (bv 0 (bitvector 64)))	; Register: R6
                     (REG (bv 0 (bitvector 64)))	; Register: R7
                     (REG (bv 18374650214615460208 (bitvector 64)))	; Register: R8
                     (REG (bv 0 (bitvector 64)))	; Register: R9
                     (REG (bv 0 (bitvector 64)))	; Register: R10
                     (REG (bv 8644518764699043981 (bitvector 64)))	; Register: R11
                     (REG (bv 0 (bitvector 64)))	; Register: R12
                     (REG (bv 0 (bitvector 64)))	; Register: R13
                     (REG (bv 0 (bitvector 64)))	; Register: R14
                     (REG (bv 0 (bitvector 64)))	; Register: R15
                     (REG (bv 0 (bitvector 64)))	; Register: R16
                     (REG (bv 0 (bitvector 64)))	; Register: R17
                     (REG (bv 9802225311160273147 (bitvector 64)))	; Register: R18
                     (REG (bv 0 (bitvector 64)))	; Register: R19
                     (REG (bv 0 (bitvector 64)))	; Register: R20
                     (REG (bv 0 (bitvector 64)))	; Register: R21
                     (REG (bv 0 (bitvector 64)))	; Register: R22
                     (REG (bv 0 (bitvector 64)))	; Register: R23
                     (REG (bv 0 (bitvector 64)))	; Register: R24
                     (REG (bv 0 (bitvector 64)))	; Register: R25
                     (REG (bv 0 (bitvector 64)))	; Register: R26
                     (REG (bv 0 (bitvector 64)))	; Register: R27
                     (REG (bv 72093861243721352 (bitvector 64)))	; Register: R28
                     (REG (bv 0 (bitvector 64)))	; Register: R29
                     (REG (bv 0 (bitvector 64)))	; Register: R30
                     (REG (bv 4194320 (bitvector 64)))	; Register: ip
                     )

	                  ; Memory
                    (vector-immutable
                     )

	                  ; Instruction Address
                    (bv 4194320 (bitvector 64))

	                  ; Operands
                    (vector-immutable
                     )
))

; Instruction: str     x0, [x28, x3]
(define p121-r1_5 (make-run	 ; Registers
	                  (vector-immutable
                     (REG (bv 1 (bitvector 8)))	; Register: ProcState_C
                     (REG (bv 0 (bitvector 8)))	; Register: ProcState_N
                     (REG (bv 0 (bitvector 8)))	; Register: ProcState_V
                     (REG (bv 1 (bitvector 8)))	; Register: ProcState_Z
                     (REG (bv 0 (bitvector 64)))	; Register: SP_EL0
                     (REG (bv 0 (bitvector 64)))	; Register: R0
                     (REG (bv 0 (bitvector 64)))	; Register: R1
                     (REG (bv 0 (bitvector 64)))	; Register: R2
                     (REG (bv 18374650214615460208 (bitvector 64)))	; Register: R3
                     (REG (bv 0 (bitvector 64)))	; Register: R4
                     (REG (bv 0 (bitvector 64)))	; Register: R5
                     (REG (bv 0 (bitvector 64)))	; Register: R6
                     (REG (bv 0 (bitvector 64)))	; Register: R7
                     (REG (bv 18374650214615460208 (bitvector 64)))	; Register: R8
                     (REG (bv 0 (bitvector 64)))	; Register: R9
                     (REG (bv 0 (bitvector 64)))	; Register: R10
                     (REG (bv 8644518764699043981 (bitvector 64)))	; Register: R11
                     (REG (bv 0 (bitvector 64)))	; Register: R12
                     (REG (bv 0 (bitvector 64)))	; Register: R13
                     (REG (bv 0 (bitvector 64)))	; Register: R14
                     (REG (bv 0 (bitvector 64)))	; Register: R15
                     (REG (bv 0 (bitvector 64)))	; Register: R16
                     (REG (bv 0 (bitvector 64)))	; Register: R17
                     (REG (bv 9802225311160273147 (bitvector 64)))	; Register: R18
                     (REG (bv 0 (bitvector 64)))	; Register: R19
                     (REG (bv 0 (bitvector 64)))	; Register: R20
                     (REG (bv 0 (bitvector 64)))	; Register: R21
                     (REG (bv 0 (bitvector 64)))	; Register: R22
                     (REG (bv 0 (bitvector 64)))	; Register: R23
                     (REG (bv 0 (bitvector 64)))	; Register: R24
                     (REG (bv 0 (bitvector 64)))	; Register: R25
                     (REG (bv 0 (bitvector 64)))	; Register: R26
                     (REG (bv 0 (bitvector 64)))	; Register: R27
                     (REG (bv 72093861243721352 (bitvector 64)))	; Register: R28
                     (REG (bv 0 (bitvector 64)))	; Register: R29
                     (REG (bv 0 (bitvector 64)))	; Register: R30
                     (REG (bv 4194324 (bitvector 64)))	; Register: ip
                     )

	                  ; Memory
                    (vector-immutable
                     )

	                  ; Instruction Address
                    (bv 4194324 (bitvector 64))

	                  ; Operands
                    (vector-immutable
                     (OPERAND (bv 0 (bitvector 64)))
                     (OPERAND (bv 2149629944 (bitvector 64)))
                     )
))

; Instruction: nop     
(define p121-r1_6 (make-run	 ; Registers
	                  (vector-immutable
                     (REG (bv 1 (bitvector 8)))	; Register: ProcState_C
                     (REG (bv 0 (bitvector 8)))	; Register: ProcState_N
                     (REG (bv 0 (bitvector 8)))	; Register: ProcState_V
                     (REG (bv 1 (bitvector 8)))	; Register: ProcState_Z
                     (REG (bv 0 (bitvector 64)))	; Register: SP_EL0
                     (REG (bv 0 (bitvector 64)))	; Register: R0
                     (REG (bv 0 (bitvector 64)))	; Register: R1
                     (REG (bv 0 (bitvector 64)))	; Register: R2
                     (REG (bv 18374650214615460208 (bitvector 64)))	; Register: R3
                     (REG (bv 0 (bitvector 64)))	; Register: R4
                     (REG (bv 0 (bitvector 64)))	; Register: R5
                     (REG (bv 0 (bitvector 64)))	; Register: R6
                     (REG (bv 0 (bitvector 64)))	; Register: R7
                     (REG (bv 18374650214615460208 (bitvector 64)))	; Register: R8
                     (REG (bv 0 (bitvector 64)))	; Register: R9
                     (REG (bv 0 (bitvector 64)))	; Register: R10
                     (REG (bv 8644518764699043981 (bitvector 64)))	; Register: R11
                     (REG (bv 0 (bitvector 64)))	; Register: R12
                     (REG (bv 0 (bitvector 64)))	; Register: R13
                     (REG (bv 0 (bitvector 64)))	; Register: R14
                     (REG (bv 0 (bitvector 64)))	; Register: R15
                     (REG (bv 0 (bitvector 64)))	; Register: R16
                     (REG (bv 0 (bitvector 64)))	; Register: R17
                     (REG (bv 9802225311160273147 (bitvector 64)))	; Register: R18
                     (REG (bv 0 (bitvector 64)))	; Register: R19
                     (REG (bv 0 (bitvector 64)))	; Register: R20
                     (REG (bv 0 (bitvector 64)))	; Register: R21
                     (REG (bv 0 (bitvector 64)))	; Register: R22
                     (REG (bv 0 (bitvector 64)))	; Register: R23
                     (REG (bv 0 (bitvector 64)))	; Register: R24
                     (REG (bv 0 (bitvector 64)))	; Register: R25
                     (REG (bv 0 (bitvector 64)))	; Register: R26
                     (REG (bv 0 (bitvector 64)))	; Register: R27
                     (REG (bv 72093861243721352 (bitvector 64)))	; Register: R28
                     (REG (bv 0 (bitvector 64)))	; Register: R29
                     (REG (bv 0 (bitvector 64)))	; Register: R30
                     (REG (bv 4194328 (bitvector 64)))	; Register: ip
                     )

	                  ; Memory
                    (vector-immutable
                     )

	                  ; Instruction Address
                    (bv 4194328 (bitvector 64))

	                  ; Operands
                    (vector-immutable
                     )
))

; Instruction: sub     x12, x22, x0
(define p121-r1_7 (make-run	 ; Registers
	                  (vector-immutable
                     (REG (bv 1 (bitvector 8)))	; Register: ProcState_C
                     (REG (bv 0 (bitvector 8)))	; Register: ProcState_N
                     (REG (bv 0 (bitvector 8)))	; Register: ProcState_V
                     (REG (bv 1 (bitvector 8)))	; Register: ProcState_Z
                     (REG (bv 0 (bitvector 64)))	; Register: SP_EL0
                     (REG (bv 0 (bitvector 64)))	; Register: R0
                     (REG (bv 0 (bitvector 64)))	; Register: R1
                     (REG (bv 0 (bitvector 64)))	; Register: R2
                     (REG (bv 18374650214615460208 (bitvector 64)))	; Register: R3
                     (REG (bv 0 (bitvector 64)))	; Register: R4
                     (REG (bv 0 (bitvector 64)))	; Register: R5
                     (REG (bv 0 (bitvector 64)))	; Register: R6
                     (REG (bv 0 (bitvector 64)))	; Register: R7
                     (REG (bv 18374650214615460208 (bitvector 64)))	; Register: R8
                     (REG (bv 0 (bitvector 64)))	; Register: R9
                     (REG (bv 0 (bitvector 64)))	; Register: R10
                     (REG (bv 8644518764699043981 (bitvector 64)))	; Register: R11
                     (REG (bv 0 (bitvector 64)))	; Register: R12
                     (REG (bv 0 (bitvector 64)))	; Register: R13
                     (REG (bv 0 (bitvector 64)))	; Register: R14
                     (REG (bv 0 (bitvector 64)))	; Register: R15
                     (REG (bv 0 (bitvector 64)))	; Register: R16
                     (REG (bv 0 (bitvector 64)))	; Register: R17
                     (REG (bv 9802225311160273147 (bitvector 64)))	; Register: R18
                     (REG (bv 0 (bitvector 64)))	; Register: R19
                     (REG (bv 0 (bitvector 64)))	; Register: R20
                     (REG (bv 0 (bitvector 64)))	; Register: R21
                     (REG (bv 0 (bitvector 64)))	; Register: R22
                     (REG (bv 0 (bitvector 64)))	; Register: R23
                     (REG (bv 0 (bitvector 64)))	; Register: R24
                     (REG (bv 0 (bitvector 64)))	; Register: R25
                     (REG (bv 0 (bitvector 64)))	; Register: R26
                     (REG (bv 0 (bitvector 64)))	; Register: R27
                     (REG (bv 72093861243721352 (bitvector 64)))	; Register: R28
                     (REG (bv 0 (bitvector 64)))	; Register: R29
                     (REG (bv 0 (bitvector 64)))	; Register: R30
                     (REG (bv 4194332 (bitvector 64)))	; Register: ip
                     )

	                  ; Memory
                    (vector-immutable
                     )

	                  ; Instruction Address
                    (bv 4194332 (bitvector 64))

	                  ; Operands
                    (vector-immutable
                     (OPERAND (bv 0 (bitvector 64)))
                     (OPERAND (bv 0 (bitvector 64)))
                     (OPERAND (bv 0 (bitvector 64)))
                     (OPERAND (bv 0 (bitvector 64)))
                     )
))

; Instruction: and     x25, x0, x14
(define p121-r1_8 (make-run	 ; Registers
	                  (vector-immutable
                     (REG (bv 1 (bitvector 8)))	; Register: ProcState_C
                     (REG (bv 0 (bitvector 8)))	; Register: ProcState_N
                     (REG (bv 0 (bitvector 8)))	; Register: ProcState_V
                     (REG (bv 1 (bitvector 8)))	; Register: ProcState_Z
                     (REG (bv 0 (bitvector 64)))	; Register: SP_EL0
                     (REG (bv 0 (bitvector 64)))	; Register: R0
                     (REG (bv 0 (bitvector 64)))	; Register: R1
                     (REG (bv 0 (bitvector 64)))	; Register: R2
                     (REG (bv 18374650214615460208 (bitvector 64)))	; Register: R3
                     (REG (bv 0 (bitvector 64)))	; Register: R4
                     (REG (bv 0 (bitvector 64)))	; Register: R5
                     (REG (bv 0 (bitvector 64)))	; Register: R6
                     (REG (bv 0 (bitvector 64)))	; Register: R7
                     (REG (bv 18374650214615460208 (bitvector 64)))	; Register: R8
                     (REG (bv 0 (bitvector 64)))	; Register: R9
                     (REG (bv 0 (bitvector 64)))	; Register: R10
                     (REG (bv 8644518764699043981 (bitvector 64)))	; Register: R11
                     (REG (bv 0 (bitvector 64)))	; Register: R12
                     (REG (bv 0 (bitvector 64)))	; Register: R13
                     (REG (bv 0 (bitvector 64)))	; Register: R14
                     (REG (bv 0 (bitvector 64)))	; Register: R15
                     (REG (bv 0 (bitvector 64)))	; Register: R16
                     (REG (bv 0 (bitvector 64)))	; Register: R17
                     (REG (bv 9802225311160273147 (bitvector 64)))	; Register: R18
                     (REG (bv 0 (bitvector 64)))	; Register: R19
                     (REG (bv 0 (bitvector 64)))	; Register: R20
                     (REG (bv 0 (bitvector 64)))	; Register: R21
                     (REG (bv 0 (bitvector 64)))	; Register: R22
                     (REG (bv 0 (bitvector 64)))	; Register: R23
                     (REG (bv 0 (bitvector 64)))	; Register: R24
                     (REG (bv 0 (bitvector 64)))	; Register: R25
                     (REG (bv 0 (bitvector 64)))	; Register: R26
                     (REG (bv 0 (bitvector 64)))	; Register: R27
                     (REG (bv 72093861243721352 (bitvector 64)))	; Register: R28
                     (REG (bv 0 (bitvector 64)))	; Register: R29
                     (REG (bv 0 (bitvector 64)))	; Register: R30
                     (REG (bv 4194336 (bitvector 64)))	; Register: ip
                     )

	                  ; Memory
                    (vector-immutable
                     )

	                  ; Instruction Address
                    (bv 4194336 (bitvector 64))

	                  ; Operands
                    (vector-immutable
                     (OPERAND (bv 0 (bitvector 64)))
                     (OPERAND (bv 0 (bitvector 64)))
                     (OPERAND (bv 0 (bitvector 64)))
                     (OPERAND (bv 0 (bitvector 64)))
                     )
))

; Instruction: and     x17, x19, x22
(define p121-r1_9 (make-run	 ; Registers
	                  (vector-immutable
                     (REG (bv 1 (bitvector 8)))	; Register: ProcState_C
                     (REG (bv 0 (bitvector 8)))	; Register: ProcState_N
                     (REG (bv 0 (bitvector 8)))	; Register: ProcState_V
                     (REG (bv 1 (bitvector 8)))	; Register: ProcState_Z
                     (REG (bv 0 (bitvector 64)))	; Register: SP_EL0
                     (REG (bv 0 (bitvector 64)))	; Register: R0
                     (REG (bv 0 (bitvector 64)))	; Register: R1
                     (REG (bv 0 (bitvector 64)))	; Register: R2
                     (REG (bv 18374650214615460208 (bitvector 64)))	; Register: R3
                     (REG (bv 0 (bitvector 64)))	; Register: R4
                     (REG (bv 0 (bitvector 64)))	; Register: R5
                     (REG (bv 0 (bitvector 64)))	; Register: R6
                     (REG (bv 0 (bitvector 64)))	; Register: R7
                     (REG (bv 18374650214615460208 (bitvector 64)))	; Register: R8
                     (REG (bv 0 (bitvector 64)))	; Register: R9
                     (REG (bv 0 (bitvector 64)))	; Register: R10
                     (REG (bv 8644518764699043981 (bitvector 64)))	; Register: R11
                     (REG (bv 0 (bitvector 64)))	; Register: R12
                     (REG (bv 0 (bitvector 64)))	; Register: R13
                     (REG (bv 0 (bitvector 64)))	; Register: R14
                     (REG (bv 0 (bitvector 64)))	; Register: R15
                     (REG (bv 0 (bitvector 64)))	; Register: R16
                     (REG (bv 0 (bitvector 64)))	; Register: R17
                     (REG (bv 9802225311160273147 (bitvector 64)))	; Register: R18
                     (REG (bv 0 (bitvector 64)))	; Register: R19
                     (REG (bv 0 (bitvector 64)))	; Register: R20
                     (REG (bv 0 (bitvector 64)))	; Register: R21
                     (REG (bv 0 (bitvector 64)))	; Register: R22
                     (REG (bv 0 (bitvector 64)))	; Register: R23
                     (REG (bv 0 (bitvector 64)))	; Register: R24
                     (REG (bv 0 (bitvector 64)))	; Register: R25
                     (REG (bv 0 (bitvector 64)))	; Register: R26
                     (REG (bv 0 (bitvector 64)))	; Register: R27
                     (REG (bv 72093861243721352 (bitvector 64)))	; Register: R28
                     (REG (bv 0 (bitvector 64)))	; Register: R29
                     (REG (bv 0 (bitvector 64)))	; Register: R30
                     (REG (bv 4194340 (bitvector 64)))	; Register: ip
                     )

	                  ; Memory
                    (vector-immutable
                     )

	                  ; Instruction Address
                    (bv 4194340 (bitvector 64))

	                  ; Operands
                    (vector-immutable
                     (OPERAND (bv 0 (bitvector 64)))
                     (OPERAND (bv 0 (bitvector 64)))
                     (OPERAND (bv 0 (bitvector 64)))
                     (OPERAND (bv 0 (bitvector 64)))
                     )
))

; Instruction: ldr     x10, [x11, x18]
(define p121-r1_10 (make-run	 ; Registers
	                   (vector-immutable
                      (REG (bv 1 (bitvector 8)))	; Register: ProcState_C
                      (REG (bv 0 (bitvector 8)))	; Register: ProcState_N
                      (REG (bv 0 (bitvector 8)))	; Register: ProcState_V
                      (REG (bv 1 (bitvector 8)))	; Register: ProcState_Z
                      (REG (bv 0 (bitvector 64)))	; Register: SP_EL0
                      (REG (bv 0 (bitvector 64)))	; Register: R0
                      (REG (bv 0 (bitvector 64)))	; Register: R1
                      (REG (bv 0 (bitvector 64)))	; Register: R2
                      (REG (bv 18374650214615460208 (bitvector 64)))	; Register: R3
                      (REG (bv 0 (bitvector 64)))	; Register: R4
                      (REG (bv 0 (bitvector 64)))	; Register: R5
                      (REG (bv 0 (bitvector 64)))	; Register: R6
                      (REG (bv 0 (bitvector 64)))	; Register: R7
                      (REG (bv 18374650214615460208 (bitvector 64)))	; Register: R8
                      (REG (bv 0 (bitvector 64)))	; Register: R9
                      (REG (bv 0 (bitvector 64)))	; Register: R10
                      (REG (bv 8644518764699043981 (bitvector 64)))	; Register: R11
                      (REG (bv 0 (bitvector 64)))	; Register: R12
                      (REG (bv 0 (bitvector 64)))	; Register: R13
                      (REG (bv 0 (bitvector 64)))	; Register: R14
                      (REG (bv 0 (bitvector 64)))	; Register: R15
                      (REG (bv 0 (bitvector 64)))	; Register: R16
                      (REG (bv 0 (bitvector 64)))	; Register: R17
                      (REG (bv 9802225311160273147 (bitvector 64)))	; Register: R18
                      (REG (bv 0 (bitvector 64)))	; Register: R19
                      (REG (bv 0 (bitvector 64)))	; Register: R20
                      (REG (bv 0 (bitvector 64)))	; Register: R21
                      (REG (bv 0 (bitvector 64)))	; Register: R22
                      (REG (bv 0 (bitvector 64)))	; Register: R23
                      (REG (bv 0 (bitvector 64)))	; Register: R24
                      (REG (bv 0 (bitvector 64)))	; Register: R25
                      (REG (bv 0 (bitvector 64)))	; Register: R26
                      (REG (bv 0 (bitvector 64)))	; Register: R27
                      (REG (bv 72093861243721352 (bitvector 64)))	; Register: R28
                      (REG (bv 0 (bitvector 64)))	; Register: R29
                      (REG (bv 0 (bitvector 64)))	; Register: R30
                      (REG (bv 4194344 (bitvector 64)))	; Register: ip
                      )

	                   ; Memory
                     (vector-immutable
                      )

	                   ; Instruction Address
                     (bv 4194344 (bitvector 64))

	                   ; Operands
                     (vector-immutable
                      (OPERAND (bv 0 (bitvector 64)))
                      (OPERAND (bv 2149765512 (bitvector 64)))
                      (OPERAND (bv 0 (bitvector 64)))
                      )
))

(define p121-r1 (list p121-r1_0 p121-r1_1 p121-r1_2 p121-r1_3 p121-r1_4 p121-r1_5 p121-r1_6 p121-r1_7 p121-r1_8 p121-r1_9 p121-r1_10))

(define myexpr (birexp #:depth 3))

(define idx (index #:depth 1))

(define c-soft-constraints (count false? (list
				(diff1 c51-r0 c51-r1 myexpr idx)
				(diff1 c52-r0 c52-r1 myexpr idx)
				)))
(define p-soft-constraints (count false? (list
        (no-diff1 p121-r0 p121-r1 myexpr idx)
				)))


(current-solver)
(require rosette/solver/smt/cvc5)

; wget https://github.com/cvc5/cvc5/releases/download/cvc5-1.0.7/cvc5-Linux
; sudo chmod -x cvc5-Linux
; sudo cp cvc5-Linux '/home/tiziano/.racket/8.11.1/pkgs/rosette/bin/cvc5'

;(current-solver (cvc5 #:path "/home/tiziano/Downloads/cvc5-Linux"))
(current-solver (cvc5))
;(cvc5-available?)
(current-solver)

#|
; solver-minimize: optimization isn't supported by solver CVC5

(define sol (with-handlers ([exn:fail? (lambda (e) e)])
(with-limits 3000 #f ; seconds and megabytes limits
		(optimize
			#:minimize (list (+ c-soft-constraints p-soft-constraints))
			#:guarantee
			(begin
				(assert (< c-soft-constraints 2))
				(assert (< p-soft-constraints 2))
				)))))
|#

(define start-time (current-seconds))
(define sol 
  (solve
   (begin
     (assert (< c-soft-constraints 2))
     (assert (< p-soft-constraints 2))
     )))

(define end-time (current-seconds))

(unless (sat? sol)
	(when (unsat? sol)
		(printf "Solution UNSAT\n"))
	(when (exn:fail? sol)
		(printf "Exception: ~a\n" (exn-message sol)))
	(exit))
(print-forms sol)

(define addr1 (run-addr (list-ref c51-r0 (sol idx))))
(define addr2 (run-addr (list-ref c51-r1 (sol idx))))
(assert (eq? addr1 addr2))
(printf "Address:\n")
(printf "~a" addr1)

(printf "\nDEBUG INFO\n")
(when debug?
	(begin
		(evaluate (list c-soft-constraints p-soft-constraints) sol)))

(printf "Time taken: ~a seconds\n" (- end-time start-time))
