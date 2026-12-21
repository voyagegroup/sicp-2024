#lang sicp

(#%require racket/include)
(#%require (only racket/base file))

(include (file "../5.5.0/ryu/compiler.rkt"))
(include (file "../5.5.0/ryu/syntax.rkt"))

;; まず変換結果を確認
(scan-out-defines
 '((define a 1)
   (define (f y) (+ a y))
   (f x)))

;; 続いて生成コードを確認
(for-each
 (lambda (instruction)
   (display instruction)
   (newline))
 (statements
  (compile
   '(lambda (x)
      (define a 1)
      (define (f y) (+ a y))
      (f x))
   'val
   'next
   '())))


#|
Welcome to DrRacket, version 8.12 [cs].
Language: sicp, with debugging; memory limit: 128 MB.
(((lambda (a f) (set! a 1) (set! f (lambda (y) (+ a y))) (f x)) '*unassigned* '*unassigned*))
body compile-env: ((x))
body compile-env: ((a f) (x))
body compile-env: ((y) (a f) (x))
(save continue)
(assign val (op make-compiled-procedure) (label entry1) (reg env))
(restore continue)
(goto (label after-lambda2))
entry1
(assign env (op compiled-procedure-env) (reg proc))
(assign env (op extend-environment) (const (x)) (reg argl) (reg env))
(save continue)
(save env)
(save continue)
(assign proc (op make-compiled-procedure) (label entry3) (reg env))
(restore continue)
(goto (label after-lambda4))
entry3
(assign env (op compiled-procedure-env) (reg proc))
(assign env (op extend-environment) (const (a f)) (reg argl) (reg env))
(save continue)
(save env)
(save continue)
(save env)
(save continue)
(assign val (const 1))
(restore continue)
(restore env)
(perform (op lexical-address-set!) (const (0 0)) (reg val) (reg env))
(assign val (const ok))
(restore continue)
(restore env)
(restore continue)
(save continue)
(save env)
(save continue)
(save env)
(save continue)
(assign val (op make-compiled-procedure) (label entry5) (reg env))
(restore continue)
(goto (label after-lambda6))
entry5
(assign env (op compiled-procedure-env) (reg proc))
(assign env (op extend-environment) (const (y)) (reg argl) (reg env))
(save continue)
(save env)
(save continue)
(assign arg1 (op lexical-address-lookup) (const (1 0)) (reg env))
(restore continue)
(restore env)
(save arg1)
(save continue)
(assign arg2 (op lexical-address-lookup) (const (0 0)) (reg env))
(restore continue)
(restore arg1)
(assign val (op +) (reg arg1) (reg arg2))
(restore continue)
(goto (reg continue))
after-lambda6
(restore env)
(perform (op lexical-address-set!) (const (0 1)) (reg val) (reg env))
(assign val (const ok))
(restore continue)
(restore env)
(restore continue)
(save continue)
(save env)
(save continue)
(assign proc (op lexical-address-lookup) (const (0 1)) (reg env))
(restore continue)
(restore env)
(restore continue)
(save continue)
(save proc)
(save continue)
(assign val (op lexical-address-lookup) (const (1 0)) (reg env))
(restore continue)
(assign argl (op list) (reg val))
(assign argl (op reverse) (reg argl))
(restore proc)
(restore continue)
(test (op primitive-procedure?) (reg proc))
(branch (label primitive-branch7))
compiled-branch8
(assign val (op compiled-procedure-entry) (reg proc))
(goto (reg val))
primitive-branch7
(save continue)
(assign val (op apply-primitive-procedure) (reg proc) (reg argl))
(restore continue)
(goto (reg continue))
after-call9
after-lambda4
(restore env)
(restore continue)
(save continue)
(save proc)
(save env)
(save continue)
(assign val (const *unassigned*))
(restore continue)
(assign argl (op list) (reg val))
(restore env)
(save argl)
(save continue)
(assign val (const *unassigned*))
(restore continue)
(restore argl)
(assign argl (op cons) (reg val) (reg argl))
(assign argl (op reverse) (reg argl))
(restore proc)
(restore continue)
(test (op primitive-procedure?) (reg proc))
(branch (label primitive-branch10))
compiled-branch11
(assign val (op compiled-procedure-entry) (reg proc))
(goto (reg val))
primitive-branch10
(save continue)
(assign val (op apply-primitive-procedure) (reg proc) (reg argl))
(restore continue)
(goto (reg continue))
after-call12
after-lambda2
> 
|#