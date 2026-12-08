再帰的

```
(define (factorial n)
  (if (= n 1)
      1
      (* (factorial (- n 1)) n)))
```

反復的

```
(define (factorial n)
  (define (iter product counter)
    (if (> counter n)
        product
        (iter (* counter product)
              (+ counter 1))))
  (iter 1 1))
```

## 処理を追う

n = 4 とする

### iterの開始

(iter 1 1) を受け取る
product = 1, counter = 1

```
entry3
(assign env (op compiled-procedure-env) (reg proc))
(assign env (op extend-environment) (const (product counter)) (reg argl) (reg env))
```

### 判定

```
;; > の手続きを proc に入れる
(assign proc (op lookup-variable-value) (const >) (reg env))

;; n の値 4 を取得 → argl = (4)
(assign val (op lookup-variable-value) (const n) (reg env))
(assign argl (op list) (reg val))

;; counter の値 1 を取得 → argl = (1 4)
(assign val (op lookup-variable-value) (const counter) (reg env))
(assign argl (op cons) (reg val) (reg argl))

;; op は基本手続きなのでbranch8に飛ぶ
(test (op primitive-procedure?) (reg proc))
(branch (label primitive-branch8))
```

```
;; (> 1 4) の結果の false が val に入る
primitive-branch8
(assign val (op apply-primitive-procedure) (reg proc) (reg argl))
```

### if の判定

gotoもbranchもないので、そのまま call10 へ

```
after-call10
(restore env)
(restore continue)

;; val が falseがチェック
(test (op false?) (reg val))
;; true なのでfalse-branch6 へ
(branch (label false-branch6))
```

### 代替部 の処理

↓ の部分

```
(iter (* counter product)
      (+ counter 1))
```

右側（`(+ counter 1)`）


```
false-branch6
(assign proc (op lookup-variable-value) (const iter) (reg env))
(save continue)
;; iter の手続きを保存
(save proc)
(save env)

;; proc が一時的に+に代わるので保存
(assign proc (op lookup-variable-value) (const +) (reg env))

;; argl = (1)
(assign val (const 1))
(assign argl (op list) (reg val))

;; counter は 1 なので、 argl = (1 1) になる
(assign val (op lookup-variable-value) (const counter) (reg env))
(assign argl (op cons) (reg val) (reg argl))

;; proc は + でprimitiveなので14へ
(test (op primitive-procedure?) (reg proc))
(branch (label primitive-branch14))

primitive-branch14
;; proc は + , argl は (1 1) なので、(+ 1 1) を実行して val = 2
(assign val (op apply-primitive-procedure) (reg proc) (reg argl))
```

左側（`(* counter product)`）

```
after-call16

;; argl に 右側の結果 (2)
(assign argl (op list) (reg val))
(restore env)
(save argl) ;; (2) を退避

;; proc を * へ
(assign proc (op lookup-variable-value) (const *) (reg env))

;; product の 1 を取り出して val へ
(assign val (op lookup-variable-value) (const product) (reg env))

;; argl = (1)
(assign argl (op list) (reg val))

;; counter の 1 を取り出して val へ
(assign val (op lookup-variable-value) (const counter) (reg env))

;; argl を (counter, product) にする。 今回は (1, 1)
(assign argl (op cons) (reg val) (reg argl))

;; * は基本手続きなのでbranch11へ
(test (op primitive-procedure?) (reg proc))
(branch (label primitive-branch11))

primitive-branch11

;; proc は *, argl は (1, 1)
;; (* 1 1) で val = 1
(assign val (op apply-primitive-procedure) (reg proc) (reg argl))
```

右と左が揃った

```
after-call13

;; 保存していたargl (2) を復元する
(restore argl)

;; argl を (1, 2) へ。 これは次のproduct と counter
(assign argl (op cons) (reg val) (reg argl))

;; + や * のために保存していた iter の手続きを復元
(restore proc)
(restore continue)

;; iter は基本手続きじゃないのでfalse
(test (op primitive-procedure?) (reg proc))
(branch (label primitive-branch17))


compiled-branch18

;; proc に入っている iter から、実行開始位置を取り出して、entry3の位置へ
(assign val (op compiled-procedure-entry) (reg proc))
(goto (reg val))

;; 次の反復処理では、 argl = (1 2) になっている
```

## 再帰との違い

continue をどう扱うかが異なっている。

再帰処理


`(* 4 (factorial 3))` を処理するためには、

1. factorial(3) を呼ぶ
2. その結果がかえるのを待つ（再帰されつつ、6がかえる）
3. 戻ってきた結果に4をかける
4. 自分の呼び出しもと

factorial(4) のためには factorial(3) が必要であり、 (3) はそのままでは答えにならない。
continue に戻ってきて掛け算をする場所を覚える必要がある。

反復処理

1. (* 2 1) を計算する
2. (+ 2 1) を計算する
3. (iter 2 3) を呼ぶ

iter が返した値は、その時点での iter の答えになる。

```
再帰版：次を呼ぶ → 答えを受け取る → 掛け算する
反復版：掛け算する → 次を呼ぶ → その答えをそのまま使う
```





