#lang sicp

(#%require (prefix orig: (file "../0.0/noza-translator.rkt"))
           (prefix no-opt: "noza-translator.rkt"))

(define (print-code title seq)
  (display title)
  (newline)
  (for-each (lambda (inst)
              (write inst)
              (newline))
            (orig:statements seq))
  (newline))

(print-code "=== Original preserving: (+ 1 2) ==="
            (orig:compile '(+ 1 2) 'val 'next))

(print-code "=== Always save/restore preserving: (+ 1 2) ==="
            (no-opt:compile '(+ 1 2) 'val 'next))

; === Original preserving: (+ 1 2) ===
; (assign proc (op lookup-variable-value) (const +) (reg env))
; (assign val (const 2))
; (assign argl (op list) (reg val))
; (assign val (const 1))
; (assign argl (op cons) (reg val) (reg argl))
; (test (op primitive-procedure?) (reg proc))
; (branch (label primitive-branch1))
; compiled-branch2
; (assign continue (label after-call3))
; (assign val (op compiled-procedure-entry) (reg proc))
; (goto (reg val))
; primitive-branch1
; (assign val (op apply-primitive-procedure) (reg proc) (reg argl))
; after-call3

; === Always save/restore preserving: (+ 1 2) ===
; (save continue)
; (save env)
; (save continue)
; (assign proc (op lookup-variable-value) (const +) (reg env))
; (restore continue)
; (restore env)
; (restore continue)
; (save continue)
; (save proc)
; (save env)
; (save continue)
; (assign val (const 2))
; (restore continue)
; (assign argl (op list) (reg val))
; (restore env)
; (save argl)
; (save continue)
; (assign val (const 1))
; (restore continue)
; (restore argl)
; (assign argl (op cons) (reg val) (reg argl))
; (restore proc)
; (restore continue)
; (test (op primitive-procedure?) (reg proc))
; (branch (label primitive-branch1))
; compiled-branch2
; (assign continue (label after-call3))
; (assign val (op compiled-procedure-entry) (reg proc))
; (goto (reg val))
; primitive-branch1
; (save continue)
; (assign val (op apply-primitive-procedure) (reg proc) (reg argl))
; (restore continue)
; after-call3
