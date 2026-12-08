## 現状確認

```
(for-each
 (lambda (instruction)
   (display instruction)
   (newline))
 (statements
  (compile '42 'val 'next)))
```

```
(assign val (const 42))
```

save と rstoreが実行されていない

## 方針

preserving の保存が必要かどうかの判定を消し、常にレジスタを保存・復元するようにする。

## 修正後

常にsave restoreするようになった

```
(save continue)
(assign val (const 42))
(restore continue)
```

