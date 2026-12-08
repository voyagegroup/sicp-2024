## 現状確認

```
(for-each
 (lambda (instruction)
   (display instruction)
   (newline))
 (statements
  (compile '(f a b c) 'val 'next)))
```

たしかに、f → c → b → a になっている。

```
(assign proc (op lookup-variable-value) (const f) (reg env))
(assign val (op lookup-variable-value) (const c) (reg env))
(assign argl (op list) (reg val))
(assign val (op lookup-variable-value) (const b) (reg env))
(assign argl (op cons) (reg val) (reg argl))
(assign val (op lookup-variable-value) (const a) (reg env))
```

## 順序を決めている処理

`construct-arglist` の `(let ((operand-codes (reverse operand-codes))))` で逆順にして接続している。

## 逆にする

単純にreverseを消すと、、完成する引数リストが逆順になる

```
argl = (c b a)
```

左から評価したあとにarglを反転させる。


```
(assign proc (op lookup-variable-value) (const f) (reg env))
(assign val (op lookup-variable-value) (const a) (reg env))
(assign argl (op list) (reg val))
(assign val (op lookup-variable-value) (const b) (reg env))
(assign argl (op cons) (reg val) (reg argl))
(assign val (op lookup-variable-value) (const c) (reg env))
(assign argl (op cons) (reg val) (reg argl))
(assign argl (op reverse) (reg argl))
```

