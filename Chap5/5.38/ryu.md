## a, b

いままでは以下のコードを

```
(+ a 1)
```

+ を検索 → 引数リストを作る → 手続きとして適用
とやっていた。

今回は

引数をレジスタに入れる → 直接加算

としていく。

```
Welcome to DrRacket, version 8.12 [cs].
Language: sicp, with debugging; memory limit: 128 MB.
(save continue)
(save env)
(save continue)
(assign arg1 (op lookup-variable-value) (const a) (reg env))
(restore continue)
(restore env)
(save arg1)
(save continue)
(assign arg2 (const 1))
(restore continue)
(restore arg1)
(assign val (op +) (reg arg1) (reg arg2))
(restore continue)
> 
```

## c

```
Welcome to DrRacket, version 8.12 [cs].
Language: sicp, with debugging; memory limit: 128 MB.
(save continue)
(save env)
(save continue)
(assign val (op make-compiled-procedure) (label entry1) (reg env))
(restore continue)
(goto (label after-lambda2))
entry1
(assign env (op compiled-procedure-env) (reg proc))
(assign env (op extend-environment) (const (n)) (reg argl) (reg env))
(save continue)
(save env)
(save continue)
(save env)
(save continue)
(assign arg1 (op lookup-variable-value) (const n) (reg env))
(restore continue)
(restore env)
(save arg1)
(save continue)
(assign arg2 (const 1))
(restore continue)
(restore arg1)
(assign val (op =) (reg arg1) (reg arg2))
(restore continue)
(restore env)
(restore continue)
(test (op false?) (reg val))
(branch (label false-branch4))
true-branch3
(save continue)
(assign val (const 1))
(restore continue)
(goto (reg continue))
false-branch4
(save continue)
(save env)
(save continue)
(save env)
(save continue)
(assign proc (op lookup-variable-value) (const factorial) (reg env))
(restore continue)
(restore env)
(restore continue)
(save continue)
(save proc)
(save continue)
(save env)
(save continue)
(assign arg1 (op lookup-variable-value) (const n) (reg env))
(restore continue)
(restore env)
(save arg1)
(save continue)
(assign arg2 (const 1))
(restore continue)
(restore arg1)
(assign val (op -) (reg arg1) (reg arg2))
(restore continue)
(assign argl (op list) (reg val))
(assign argl (op reverse) (reg argl))
(restore proc)
(restore continue)
(test (op primitive-procedure?) (reg proc))
(branch (label primitive-branch6))
compiled-branch7
(assign continue (label proc-return9))
(assign val (op compiled-procedure-entry) (reg proc))
(goto (reg val))
proc-return9
(assign arg1 (reg val))
(goto (label after-call8))
primitive-branch6
(save continue)
(assign arg1 (op apply-primitive-procedure) (reg proc) (reg argl))
(restore continue)
after-call8
(restore env)
(save arg1)
(save continue)
(assign arg2 (op lookup-variable-value) (const n) (reg env))
(restore continue)
(restore arg1)
(assign val (op *) (reg arg1) (reg arg2))
(restore continue)
(goto (reg continue))
after-if5
after-lambda2
(restore env)
(perform (op define-variable!) (const factorial) (reg val) (reg env))
(assign val (const ok))
(restore continue)
> 
```

ちゃんとオープンコードになっている。

```
(restore arg1)
(assign val (op =) (reg arg1) (reg arg2))
```


