# 問題 5.38

基本手続き `=`, `*`, `-`, `+` を通常の手続き呼出し（環境からの探索・`argl` の構築・`primitive-procedure?` の分岐・`apply-primitive-procedure`）としてではなく、計算機の基本演算命令として直接展開（オープンコード）できるよう翻訳器を拡張した（[noza-translator.rkt](./noza-translator.rkt)）。

共通の準備として、引数レジスタ `arg1`, `arg2` を追加し、コンパイル済み手続き呼出しが破壊し得るレジスタ一覧 `all-regs` にも追加した。

```scheme
(define all-regs '(env proc val argl continue arg1 arg2))
```

これを追加しないと、被演算子の中に手続き呼出しがある場合に `preserving` が `arg1` の破壊を検知できず、退避・回復が抜けてしまう。

---

## a. `spread-arguments`

2 つの被演算子を受け取り、それぞれを `arg1`・`arg2` を標的、接続を `next` として翻訳した命令列のリストを返す。

```scheme
(define (spread-arguments operand-list)
  (let ((arg1-code (compile (car operand-list) 'arg1 'next))
        (arg2-code (compile (cadr operand-list) 'arg2 'next)))
    (list arg1-code arg2-code)))
```

後続の演算命令と結合する際に、次のレジスタを `preserving` で保護する。

- `arg1-code` の前後：`arg2-code` が参照する可能性がある **`env`**
- `arg2-code` の前後：第 1 引数の評価結果が入り、後続の演算命令が参照する **`arg1`**
- 全体の前後：`end-with-linkage` により **`continue`**

命令列のリストを返す形にしておくことで、小問 d の任意個引数への拡張でも同じ仕組みを自然に使える。

---

## b. `=`, `*`, `-`, `+` のコード生成器と `compile` の拡張

`compile` のディスパッチでは、`(+ a 1)` のような式も `application?` に一致するため、`application?` より前に `open-code?` を配置する。

```scheme
(define (open-code? exp)
  (and (pair? exp)
       (memq (car exp) '(= * - +))))
```

2 引数用のコード生成器は次のようになる。

```scheme
(define (compile-open-code-binary op operand-list target linkage)
  (let ((arg-codes (spread-arguments operand-list)))
    (end-with-linkage
     linkage
     (preserving '(env)
                 (car arg-codes)
                 (preserving '(arg1)
                             (cadr arg-codes)
                             (make-instruction-sequence
                              '(arg1 arg2)
                              (list target)
                              `((assign ,target (op ,op) (reg arg1) (reg arg2)))))))))
```

---

## c. `factorial` での比較

再帰的 `factorial` を翻訳した結果は次のとおり（[noza.rkt](./noza.rkt)）。

```scheme
(assign val (op make-compiled-procedure) (label entry1) (reg env))
(goto (label after-lambda2))
entry1
(assign env (op compiled-procedure-env) (reg proc))
(assign env (op extend-environment) (const (n)) (reg argl) (reg env))
(assign arg1 (op lookup-variable-value) (const n) (reg env))
(assign arg2 (const 1))
(assign val (op =) (reg arg1) (reg arg2))
(test (op false?) (reg val))
(branch (label false-branch4))
true-branch3
(assign val (const 1))
(goto (reg continue))
false-branch4
(save continue)
(save env)
(assign proc (op lookup-variable-value) (const factorial) (reg env))
(assign arg1 (op lookup-variable-value) (const n) (reg env))
(assign arg2 (const 1))
(assign val (op -) (reg arg1) (reg arg2))
(assign argl (op list) (reg val))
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
(assign arg1 (op apply-primitive-procedure) (reg proc) (reg argl))
after-call8
(restore env)
(assign arg2 (op lookup-variable-value) (const n) (reg env))
(assign val (op *) (reg arg1) (reg arg2))
(restore continue)
(goto (reg continue))
after-if5
after-lambda2
(perform (op define-variable!) (const factorial) (reg val) (reg env))
(assign val (const ok))
```

オープンコードなし（図 5.17）との比較：

| 観点 | オープンコードなし | オープンコードあり |
|---|---|---|
| 命令数（ラベル除く） | 62 | 33 |
| 再帰 1 回あたりの `save` / `restore` | 6 組 | 2 組（`continue`, `env`） |
| ベースケース（`n = 1`）の `save` / `restore` | 2 組（`continue`, `env`） | 0 組 |

主な改善点：
- `(= n 1)`、`(- n 1)`、`(* ... n)` それぞれで、`proc` の探索・`argl` の構築・`primitive-procedure?` による分岐・`apply-primitive-procedure` が消滅した。
- `(= n 1)` が手続き呼出しでなくなったため、`if` 述語の前後の `save continue` / `save env` が不要になった。
- `(- n 1)` が `proc` を書き換えないため、`factorial` を保持する `save proc` / `restore proc` も不要になった。
- `(* (factorial (- n 1)) n)` では `*` 自体を `proc` に保持したり部分引数リストを `argl` に積んだりする必要がなくなり、`(factorial (- n 1))` の結果を直接 `arg1` に受け取って `arg2` の `n` と掛け合わせるだけになった。

---

## d. `+` と `*` の任意個引数対応

`+`（単位元 `0`）と `*`（単位元 `1`）について、被演算子リストを直接たどり 2 入力演算の列へ翻訳するように拡張した。

- 0 引数：単位元（`0` または `1`）を `target` / `linkage` で翻訳
- 1 引数：唯一の被演算子をそのまま `target` / `linkage` で翻訳
- 2 引数以上：最初の 2 引数を `spread-arguments` で展開し、残りの引数がある限り結果を `arg1` に累積しながら次の引数を `arg2` に評価して 2 入力演算を続ける（最後の演算だけ `target` に書き込む）。各ステップで `preserving '(arg1)` と `preserving '(env)` を適用する。

```scheme
(define (compile-open-code-multi op operand-list identity target linkage)
  (cond ((null? operand-list)
         (compile identity target linkage))
        ((null? (cdr operand-list))
         (compile (car operand-list) target linkage))
        (else
         (let* ((arg-codes (spread-arguments operand-list))
                (rest (cddr operand-list))
                (first-dest (if (null? rest) target 'arg1))
                (init-code
                 (preserving '(env)
                             (car arg-codes)
                             (preserving '(arg1)
                                         (cadr arg-codes)
                                         (make-instruction-sequence
                                          '(arg1 arg2)
                                          (list first-dest)
                                          `((assign ,first-dest (op ,op) (reg arg1) (reg arg2))))))))
           (define (extend-code acc-code remaining)
             (if (null? remaining)
                 acc-code
                 (let* ((dest (if (null? (cdr remaining)) target 'arg1))
                        (next-arg-code (compile (car remaining) 'arg2 'next))
                        (step-code
                         (preserving '(arg1)
                                     next-arg-code
                                     (make-instruction-sequence
                                      '(arg1 arg2)
                                      (list dest)
                                      `((assign ,dest (op ,op) (reg arg1) (reg arg2)))))))
                   (extend-code (preserving '(env) acc-code step-code)
                                (cdr remaining)))))
           (end-with-linkage linkage (extend-code init-code rest))))))
```

`(+ a b c d)` を標的 `val`、接続 `next` で翻訳した結果：

```scheme
(assign arg1 (op lookup-variable-value) (const a) (reg env))
(assign arg2 (op lookup-variable-value) (const b) (reg env))
(assign arg1 (op +) (reg arg1) (reg arg2))
(assign arg2 (op lookup-variable-value) (const c) (reg env))
(assign arg1 (op +) (reg arg1) (reg arg2))
(assign arg2 (op lookup-variable-value) (const d) (reg env))
(assign val (op +) (reg arg1) (reg arg2))
```

## 動作確認

レジスタ計算機に `arg1`, `arg2` と機械演算 `=`, `*`, `-`, `+` を追加し、[noza.rkt](./noza.rkt) で以下を確認した。

```sh
racket Chap5/5.38/noza.rkt
```

- `(factorial 5)` → `120`
- `(factorial-alt 5)` → `120`
- `(+ (* 2 3) (- 10 4))` → `12`
- `(+)` → `0`, `(+ 42)` → `42`, `(+ 1 2 3 4)` → `10`
- `(*)` → `1`, `(* 7)` → `7`, `(* 2 3 4 5)` → `120`
- `(+ 1 (+ 2 3 4) (* 2 3 4) 5)` → `39`
- 手続き呼出しを含む複数引数 `(+ (inc 1) (inc 2) (inc 3) (inc 4))` → `14`
