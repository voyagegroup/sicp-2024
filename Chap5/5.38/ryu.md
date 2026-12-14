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


