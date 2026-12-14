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

(struct REGn (r) #:transparent)          ; Register value.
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
(define BIExp_Mod bvurem)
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
  [operand (OPERAND (?? integer?))]
  [bexp
   (choose
    (operand)
    ;(BExp_MemConst (bir_immtype_t) (bir_immtype_t))
    (BExp_Den (BVar (REGn (?? integer?))))
    (BExp_Const (?? Bit64))
    (BExp_Cast (bcast) (bexp) (bimmt))
    (BExp_UnaryExp (buop) (bexp))
    (BExp_BinExp (bop) (bexp) (bexp))
    (BExp_BinPred (bpred) (bexp) (bexp))
    ;(BExp_MemEq (bexp) (bexp))
    (BExp_IfThenElse (bexp) (bexp) (bexp))
    ;(BExp_Load (BExp_Den (BVar "MEM")) (bexp) BEnd_LittleEndian Bit64)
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
            [b (log-error "Invalid OPERAND") (log-error b) #f]))

(define (eval-bvar bvar)
  (destruct bvar
            [(BVar var) (destruct var
                                  [(REGn r) r]
                                  [b (log-error "Invalid BVar register") (log-error b) #f])]
            [b (log-error "Invalid BVar variable") (log-error b) #f]
            ))

(define (eval-bexpr be xstate)
  (destruct be
            [(OPERAND op) (eval-operand op xstate)]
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
            [(REGn b) b]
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
