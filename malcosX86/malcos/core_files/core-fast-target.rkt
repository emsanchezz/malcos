#lang rosette
; ----------------------------------------- ;
; <Generated file>
; ----------------------------------------- ;

; ----------------- CORE ------------------ ;
(require rosette/lib/destruct) ; Value destructuring library.
(require rosette/lib/synthax) ; Synthesis library.
(require racket/match)
(require racket/sandbox)
(require racket/list)

(require "utils.rkt")

; Symbolic integers (operand indices, SLIDE bounds, the positive-example cost) are encoded as
; 16-bit bitvectors instead of unbounded integers: the whole query stays in bitvector logic,
; which together with eval-slide is much faster. All of them are far below 2^15.
(current-bitwidth 16)

; Struct definitions for our contract language.
(struct IF (pred expr) #:transparent)   ; Represents an if-expression.

; Predicates
(struct NOT (b))  ; Logical NOT.
(struct AND (b1 b2)) ; Logical AND.
(struct OR (b1 b2)) ; Logical OR.
(struct EQ (b1 b2)) ; Equality.
(struct BOOL (b)) ; Boolean value.

; Observations
(struct SLIDE (i1 i2 bs) #:transparent) ; A sliding window operation.
(struct BS (bs))  ; Bitstring value.
(struct REG (r) #:transparent)  ; Register value.
(struct POST-REG (r) #:transparent)  ; Register value.
(struct OPCODE (op) #:transparent) ; OPcode value.
(struct OPERAND (type access value post-value class) #:transparent) ; Operand value.

; For the operands
(struct OPERAND-TYPE (bs) #:transparent)
(struct OPERAND-ACCESS (bs) #:transparent)
(struct OPERAND-VALUE (bs) #:transparent)
(struct POST-OPERAND-VALUE (bs) #:transparent)
(struct OPERAND-CLASS (bs) #:transparent)

; Struct definition for a run object.
(struct run (registers opcode runops)
  #:constructor-name make-run
  #:transparent)

; Struct definition for an operand object.
(define-struct runops (type access value post-value class))

; Grammar for the actual contract.
(define-grammar (cexpr)
  [expr (IF (pred)(obsbs))]
  [pred (choose (BOOL (?? boolean?))
                ; (NOT (pred))
                (AND (pred) (pred))
                (OR (pred) (pred))
                (EQ (obsbs) (obsbs)) 
                )]
  [obsbs (choose  (OPERAND-VALUE (?? integer?))
                  (POST-OPERAND-VALUE (?? integer?))
                  (REG (choose 0 1 2 3 4 5 7))
                  (POST-REG (choose 0 1 2 3 4 5 7))
                  (BS (?? (bitvector 64)))
                  (SLIDE (?? integer?) (?? integer?) (slide-obs))
          )]
  [slide-obs  (choose (OPERAND-VALUE (?? integer?))
                      (POST-OPERAND-VALUE (?? integer?))
          )]
)


(define (diff1 r r_ expr idx)
  (define (obs-differ? obs1 obs2 obs1_ obs2_)
    (not (obs-equal expr obs1 obs2 obs1_ obs2_)))
  
  (let ((min-length (min (length r) (length r_))))
  (if (< (+ idx 1) min-length)
      (obs-differ? (list-ref r idx) (list-ref r_ idx) (list-ref r (+ idx 1)) (list-ref r_ (+ idx 1)))
      (obs-differ? (list-ref r idx) (list-ref r_ idx) (list-ref r idx) (list-ref r_ idx))))
  )
  
; Function to check if two run objects have no difference in a given expression
(define (no-diff1 r1 r2 expr idx)
  (not (diff1 r1 r2 expr idx)))

; Function to get the observation value of an expression in a run object
(define (obs-equal expr xstate1 xstate2 xstate1_ xstate2_)
  (equal? (obs expr xstate1 xstate1_) (obs expr xstate2 xstate2_))
)

; Function to get the observation value of an expression in a run object
(define (obs expr xstate xstate_)
  ; (log-debug "[obs]")
  (eval expr xstate xstate_))

; Evaluation function for expressions
(define (eval expr xstate xstate_)
  ; (log-debug "[eval]")
  (destruct expr
    [(IF pred bs) (if (eval-pred pred xstate xstate_) (list (eval-bs bs xstate xstate_)) EMPTY)]
    [_ EMPTY]))

; Empty list
(define EMPTY (list '()))


; Evaluation function for predicates.
(define (eval-pred pred xstate xstate_)
  (destruct pred
    [(BOOL b) b]
    [(NOT some-p) (not (eval-pred some-p xstate xstate_))]
    [(AND p1 p2) (and (eval-pred p1 xstate xstate_) (eval-pred p2 xstate xstate_))]
    [(OR p1 p2) (or (eval-pred p1 xstate xstate_) (eval-pred p2 xstate xstate_))]
    [(EQ bs1 bs2) (bveq (eval-bs bs1 xstate xstate_) (eval-bs bs2 xstate xstate_))]
    [bs (log-error "Got an unknown pred") (log-error bs) #f]))

; SLIDE as shift + mask: same value as (zero-extend (extract i2 i1 v) (bitvector 64)) for
; 0 <= i1 <= i2 < 64 (guaranteed by wf-expr), without enumerating every symbolic (i1, i2) pair
(define (eval-slide i1 i2 v)
  (define lo (integer->bitvector i1 (bitvector 64)))
  (define width (integer->bitvector (+ (- i2 i1) 1) (bitvector 64)))
  (bvand (bvlshr v lo) (bvsub (bvshl (bv 1 64) width) (bv 1 64))))

; Evaluation function for bit sequences.
(define (eval-bs bs xstate xstate_)
  ; (log-debug "[eval-bs]")
  (destruct bs
    [(BS b) b]
    [(SLIDE i1 i2 op) (eval-slide i1 i2 (eval-bs op xstate xstate_))]
    [(REG reg) (eval-reg reg xstate)]
    [(POST-REG reg-post) (eval-reg-post reg-post xstate_)]
    [(OPCODE op) (eval-opcode op xstate 0)]
    [(OPERAND-TYPE op) (eval-optype op xstate)]
    [(OPERAND-ACCESS op) (eval-opaccess op xstate)]
    [(OPERAND-VALUE op) (eval-opvalue op xstate)]
    [(POST-OPERAND-VALUE op) (eval-opvalue-post op xstate)]
    [b (log-error "Invalid expression for bitstring observation") (log-error b) #f]
    ))

;; ------------- HELPER FUNCTIONS -------------- ;
; Helper function to get the type of an operand.
(define (eval-optype op xstate)
  (define operand-type (vector-ref (run-runops xstate) op))
  (match operand-type
    [(OPERAND (OPERAND-TYPE t) _ _ _ _) t]
    [_ #f])
)

; Helper function to get the access of an operand.
(define (eval-opaccess op xstate)
  (define operand-access (vector-ref (run-runops xstate) op))
  (match operand-access
    [(OPERAND _ (OPERAND-ACCESS a) _ _ _) a]
    [_ #f])
)

; Helper function to get the value of an operand.
(define (eval-opvalue op xstate)
  (define operand-value (vector-ref (run-runops xstate) op))
  (match operand-value
    [(OPERAND _ _ (OPERAND-VALUE v) _ _) v]
    [_ #f])
)

; Helper function to get the post-value of an operand.
(define (eval-opvalue-post op xstate)
  (define operand-value (vector-ref (run-runops xstate) op))
  (match operand-value
    [(OPERAND _ _ _ (POST-OPERAND-VALUE v) _) v]
    [_ #f])
)

; Helper function to get the opcode of a xstate.
(define (eval-opcode opc xstate idx)
  (define opcode (vector-ref (run-opcode xstate) opc))
  (destruct opcode
    [(OPCODE bvec) bvec] 
    [else #f])
)

; Helper function to get the register value of a xstate.
(define (eval-reg reg xstate)
  (define reg-value (vector-ref (run-registers xstate) reg))
  (destruct reg-value
    [(REG bvec) bvec] 
    [else #f]))

; Helper function to get the post-register value of a xstate.
(define (eval-reg-post reg xstate)
  ; complete code
  (define reg-value (vector-ref (run-registers xstate) reg))
  (destruct reg-value
    [(REG bvec) bvec] 
    [else #f])
)


(define-grammar (index)
  [i (?? integer?)]
)

; Well-formedness of an expression: every operand index and SLIDE range must be valid for an
; instruction with num-ops operands. Asserted on the whole expression, so that sub-expressions
; the examples never evaluate (e.g. behind (OR (BOOL #t) ...)) cannot get arbitrary values.
(define (wf-expr expr num-ops)
  (destruct expr
    [(IF pred bs) (and (wf-pred pred num-ops) (wf-bs bs num-ops))]
    [_ #t]))

(define (wf-pred pred num-ops)
  (destruct pred
    [(BOOL b) #t]
    [(NOT p) (wf-pred p num-ops)]
    [(AND p1 p2) (and (wf-pred p1 num-ops) (wf-pred p2 num-ops))]
    [(OR p1 p2) (and (wf-pred p1 num-ops) (wf-pred p2 num-ops))]
    [(EQ bs1 bs2) (and (wf-bs bs1 num-ops) (wf-bs bs2 num-ops))]
    [_ #t]))

(define (wf-bs bs num-ops)
  (define (valid-op? i) (and (>= i 0) (< i num-ops)))
  (destruct bs
    [(OPERAND-VALUE i) (valid-op? i)]
    [(POST-OPERAND-VALUE i) (valid-op? i)]
    [(OPERAND-TYPE i) (valid-op? i)]
    [(OPERAND-ACCESS i) (valid-op? i)]
    [(SLIDE i1 i2 op) (and (>= i1 0) (<= i1 i2) (< i2 64) (wf-bs op num-ops))]
    [_ #t]))

; ------------- END-CORE ------------------ ;

