```
(lambda (+)
  (lambda (x y)
    (+ x y)))
```


```diff
 (save continue)
 (save env)
 (save continue)
-(assign arg1 (op lexical-address-lookup) (const (0 0)) (reg env))
+(assign proc (op lexical-address-lookup) (const (1 0)) (reg env))
 (restore continue)
 (restore env)
-(save arg1)
+(restore continue)
+(save continue)
+(save proc)
+(save env)
 (save continue)
-(assign arg2 (op lexical-address-lookup) (const (0 1)) (reg env))
+(assign val (op lexical-address-lookup) (const (0 0)) (reg env))
 (restore continue)
-(restore arg1)
-(assign val (op +) (reg arg1) (reg arg2))
+(assign argl (op list) (reg val))
+(restore env)
+(save argl)
+(save continue)
+(assign val (op lexical-address-lookup) (const (0 1)) (reg env))
+(restore continue)
+(restore argl)
+(assign argl (op cons) (reg val) (reg argl))
+(assign argl (op reverse) (reg argl))
+(restore proc)
+(restore continue)
+(test (op primitive-procedure?) (reg proc))
+(branch (label primitive-branch18))
+compiled-branch19
+(assign val (op compiled-procedure-entry) (reg proc))
+(goto (reg val))
+primitive-branch18
+(save continue)
+(assign val (op apply-primitive-procedure) (reg proc) (reg argl))
 (restore continue)
 (goto (reg continue))
```

* 削除されている
    * `(op +)` による加算
* 追加されている
    * `(1 0)` にある外側の `+` を `proc` に取得し、 `argl` に入れた引数で適用する処理

