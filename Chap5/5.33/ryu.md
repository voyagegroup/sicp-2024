## diff

```
$ diff ryu-factorial.md ryu-factorial-alt.md
3c3,4
< === factorial ===
---
>
> === factorial-alt ===
36,39c37,38
< (assign val (op lookup-variable-value) (const n) (reg env))
< (assign argl (op list) (reg val))
< (save argl)
< (assign proc (op lookup-variable-value) (const factorial) (reg env))
---
> (save env)
> (assign proc (op lookup-variable-value) (const factorial-alt) (reg env))
66c65,67
< (restore argl)
---
> (assign argl (op list) (reg val))
> (restore env)
> (assign val (op lookup-variable-value) (const n) (reg env))
81c82
< (perform (op define-variable!) (const factorial) (reg val) (reg env))
---
> (perform (op define-variable!) (const factorial-alt) (reg val) (reg env))
82a84
>
```

## false-branch4

```
(assign val (op lookup-variable-value) (const n) (reg env))
(assign argl (op list) (reg val))
(save argl)
(assign proc (op lookup-variable-value) (const factorial) (reg env))
```

```
(save env)
(assign proc (op lookup-variable-value) (const factorial-alt) (reg env))
```

## after-call14

```
(restore argl)
```

```
(assign argl (op list) (reg val))
(restore env)
(assign val (op lookup-variable-value) (const n) (reg env))
(assign argl (op cons) (reg val) (reg argl))
```

## 見つけた相違を説明せよ. どちらのプログラムがもう一方より効率的に実行するか.

factorial は `(* (factorial (- n 1)) n)))`

factorial-alt は `(* n (factorial-alt (- n 1)))))`

nの再帰呼び出しを先に読むか、あとに読むかが違う。

factorialは、再帰呼び出し前に4命令、再帰呼び出し後に共通のconsを除くと1命令。

factorial-altは、再帰呼び出し前に2命令、再帰呼び出し後に3命令。

両方とも合わせて5命令であるため、同等の効率と考える。


