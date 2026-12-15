```
Welcome to DrRacket, version 8.12 [cs].
Language: sicp, with debugging; memory limit: 128 MB.
=== 入れ子のlambda ===
body compile-env: ((x y))
body compile-env: ((a b) (x y))
body compile-env: ((z) (a b) (x y))
(save continue)
(assign val (op make-compiled-procedure) (label entry1) (reg env))
(restore continue)
(goto (label after-lambda2))
entry1
(assign env (op compiled-procedure-env) (reg proc))
(assign env (op extend-environment) (const (x y)) (reg argl) (reg env))
(save continue)
(assign val (op make-compiled-procedure) (label entry3) (reg env))
(restore continue)
(goto (reg continue))
entry3
(assign env (op compiled-procedure-env) (reg proc))
(assign env (op extend-environment) (const (a b)) (reg argl) (reg env))
(save continue)
(assign val (op make-compiled-procedure) (label entry5) (reg env))
(restore continue)
(goto (reg continue))
entry5
(assign env (op compiled-procedure-env) (reg proc))
(assign env (op extend-environment) (const (z)) (reg argl) (reg env))
(save continue)
(save env)
(save continue)
(assign arg1 (op lookup-variable-value) (const x) (reg env))
(restore continue)
(restore env)
(save arg1)
(save continue)
(assign arg2 (op lookup-variable-value) (const z) (reg env))
(restore continue)
(restore arg1)
(assign val (op +) (reg arg1) (reg arg2))
(restore continue)
(goto (reg continue))
after-lambda6
after-lambda4
after-lambda2
=== 兄弟のlambda ===
body compile-env: ((x))
body compile-env: ((a) (x))
body compile-env: ((b) (x))
(save continue)
(assign val (op make-compiled-procedure) (label entry7) (reg env))
(restore continue)
(goto (label after-lambda8))
entry7
(assign env (op compiled-procedure-env) (reg proc))
(assign env (op extend-environment) (const (x)) (reg argl) (reg env))
(save continue)
(save env)
(save continue)
(assign val (op make-compiled-procedure) (label entry9) (reg env))
(restore continue)
(goto (label after-lambda10))
entry9
(assign env (op compiled-procedure-env) (reg proc))
(assign env (op extend-environment) (const (a)) (reg argl) (reg env))
(save continue)
(assign val (op lookup-variable-value) (const a) (reg env))
(restore continue)
(goto (reg continue))
after-lambda10
(restore env)
(restore continue)
(save continue)
(assign val (op make-compiled-procedure) (label entry11) (reg env))
(restore continue)
(goto (reg continue))
entry11
(assign env (op compiled-procedure-env) (reg proc))
(assign env (op extend-environment) (const (b)) (reg argl) (reg env))
(save continue)
(assign val (op lookup-variable-value) (const b) (reg env))
(restore continue)
(goto (reg continue))
after-lambda12
after-lambda8
> 
```


```
=== 入れ子のlambda ===
body compile-env: ((x y))
body compile-env: ((a b) (x y))
body compile-env: ((z) (a b) (x y))

=== 兄弟のlambda ===
body compile-env: ((x))
body compile-env: ((a) (x))
body compile-env: ((b) (x))
(save continue)

```
