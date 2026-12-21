#lang sicp

(#%require racket/include)
(#%require (only racket/base file))

(include (file "../5.5.0/ryu/compiler.rkt"))
(include (file "../5.5.0/ryu/syntax.rkt"))

(define (show-code exp)
  (for-each
   (lambda (instruction)
     (display instruction)
     (newline))
   (statements (compile exp 'val 'next '()))))

(display "=== 入れ子の変数参照 ===")
(newline)

(show-code
 '(lambda (x)
    (lambda (y)
      (cons x y))))

(display "=== 局所変数への代入 ===")
(newline)

(show-code
 '(lambda (x)
    (lambda (y)
      (set! x y))))

(display "=== 大域変数への代入 ===")
(newline)

(show-code
 '(lambda (x)
    (set! global-value x)))

#|
Welcome to DrRacket, version 8.12 [cs].
Language: sicp, with debugging; memory limit: 128 MB.
=== 入れ子の変数参照 ===
body compile-env: ((x))
body compile-env: ((y) (x))
(save continue)
(assign val (op make-compiled-procedure) (label entry1) (reg env))
(restore continue)
(goto (label after-lambda2))
entry1
(assign env (op compiled-procedure-env) (reg proc))
(assign env (op extend-environment) (const (x)) (reg argl) (reg env))
(save continue)
(assign val (op make-compiled-procedure) (label entry3) (reg env))
(restore continue)
(goto (reg continue))
entry3
(assign env (op compiled-procedure-env) (reg proc))
(assign env (op extend-environment) (const (y)) (reg argl) (reg env))
(save continue)
(save env)
(save continue)
(assign proc (op lookup-variable-value) (const cons) (reg env))
(restore continue)
(restore env)
(restore continue)
(save continue)
(save proc)
(save env)
(save continue)
(assign val (op lexical-address-lookup) (const (1 0)) (reg env))
(restore continue)
(assign argl (op list) (reg val))
(restore env)
(save argl)
(save continue)
(assign val (op lexical-address-lookup) (const (0 0)) (reg env))
(restore continue)
(restore argl)
(assign argl (op cons) (reg val) (reg argl))
(assign argl (op reverse) (reg argl))
(restore proc)
(restore continue)
(test (op primitive-procedure?) (reg proc))
(branch (label primitive-branch5))
compiled-branch6
(assign val (op compiled-procedure-entry) (reg proc))
(goto (reg val))
primitive-branch5
(save continue)
(assign val (op apply-primitive-procedure) (reg proc) (reg argl))
(restore continue)
(goto (reg continue))
after-call7
after-lambda4
after-lambda2
=== 局所変数への代入 ===
body compile-env: ((x))
body compile-env: ((y) (x))
(save continue)
(assign val (op make-compiled-procedure) (label entry8) (reg env))
(restore continue)
(goto (label after-lambda9))
entry8
(assign env (op compiled-procedure-env) (reg proc))
(assign env (op extend-environment) (const (x)) (reg argl) (reg env))
(save continue)
(assign val (op make-compiled-procedure) (label entry10) (reg env))
(restore continue)
(goto (reg continue))
entry10
(assign env (op compiled-procedure-env) (reg proc))
(assign env (op extend-environment) (const (y)) (reg argl) (reg env))
(save continue)
(save env)
(save continue)
(assign val (op lexical-address-lookup) (const (0 0)) (reg env))
(restore continue)
(restore env)
(perform (op lexical-address-set!) (const (1 0)) (reg val) (reg env))
(assign val (const ok))
(restore continue)
(goto (reg continue))
after-lambda11
after-lambda9
=== 大域変数への代入 ===
body compile-env: ((x))
(save continue)
(assign val (op make-compiled-procedure) (label entry12) (reg env))
(restore continue)
(goto (label after-lambda13))
entry12
(assign env (op compiled-procedure-env) (reg proc))
(assign env (op extend-environment) (const (x)) (reg argl) (reg env))
(save continue)
(save env)
(save continue)
(assign val (op lexical-address-lookup) (const (0 0)) (reg env))
(restore continue)
(restore env)
(perform (op set-variable-value!) (const global-value) (reg val) (reg env))
(assign val (const ok))
(restore continue)
(goto (reg continue))
after-lambda13
> 
|#