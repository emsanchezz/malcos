#lang racket

(require racket/date)

; General purpose register encoding.
(provide RAX RBP RBX RCX RDI RDX RSI RSP R8 R9 R10 R11 R12 R13 R14 R15 PC)
(define RAX 0)  ; A eXtended
(define RBP 1)  ; Base Pointer
(define RBX 2)  ; B eXtended
(define RCX 3)  ; C eXtended
(define RDI 4)  ; Destination Index
(define RDX 5)  ; D eXtended
(define RSI 6)  ; Source Index
(define RSP 7)  ; Stack Pointer
(define R8 8)   ; R8
(define R9 9)   ; R9
(define R10 10) ; R10
(define R11 11) ; R11
(define R12 12) ; R12
(define R13 13) ; R13
(define R14 14) ; R14
(define R15 15) ; R15
(define PC 16)  ; R16

; Helper function to get the register name from the register index.
(provide get-register-name)
(define (get-register-name reg-index registers)
  (case reg-index
    ((0) RAX)
    ((1) RBP)
    ((2) RBX)
    ((3) RCX)
    ((4) RDI)
    ((5) RDX)
    ((6) RSI)
    ((7) RSP)
    ((8) R8)
    ((9) R9)
    ((10) R10)
    ((11) R11)
    ((12) R12)
    ((13) R13)
    ((14) R14)
    ((15) R15)
    ((16) PC)
    (else #f)))

; Some logging stuff.
(define log-levels '(DEBUG INFO ERROR))
(define now (seconds->date (current-seconds)))
(date-display-format 'iso-8601)

; Baase log message with severity + timestamp.
(define (log-message level . messages)
  (when (member level log-levels)
    (let ((timestamp (date->string now "~Y-~m-~d ~H:~M:~S")))
      (apply printf "[~a] [~a]: ~a\n" (list timestamp level messages)))))

(provide log-info)
(define (log-info . messages)
  (apply log-message 'INFO messages))

(provide log-debug)
(define (log-debug . messages)
  (apply log-message 'DEBUG messages))

(provide log-error)
(define (log-error . messages)
  (apply log-message 'ERROR messages))
