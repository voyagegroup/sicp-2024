# 問題 5.44

問題 5.43 の翻訳器（翻訳時環境 `cenv`・文面アドレス・`scan-out-defines`）に問題 5.38 のオープンコード基本手続きを統合し、演算子が翻訳時環境で再束縛されていない場合にのみオープンコード化するよう修正した（[noza-translator.rkt](./noza-translator.rkt)）。

## 変更点

### 1. `open-code?` で翻訳時環境 `cenv` を調べる

従来の `open-code?` は演算子名が `=`, `*`, `-`, `+` かどうかだけで判定していたため、仮引数や内部定義でこれらの名前が再束縛されても機械演算として直接展開してしまっていた。

`find-variable` で演算子名を `cenv` から探し、`'not-found`（ローカルに再束縛されていない）のときだけオープンコード対象とする。

```scheme
(define (open-code? exp cenv)
  (and (pair? exp)
       (memq (operator exp) '(= * - +))
       (eq? (find-variable (operator exp) cenv) 'not-found)))
```

- 再束縛されていない場合：`open-code?` が真になり、`(op +)` などのオープンコード命令を生成する。
- 再束縛されている場合：`open-code?` が偽になり、`compile-application` へフォールバックする。演算子も文面アドレス（`lexical-address-lookup`）で取得され、再束縛された手続きが正しく呼び出される。
- 演算子ごとに独立して判定するため、たとえば `+` だけを再束縛した場合でも、`+` は通常の手続き呼出し、`*` はオープンコードのまま維持される。

### 2. オープンコード生成器への `cenv` 伝播と `all-regs` の更新

- `compile` のディスパッチ（`application?` の直前）で `((open-code? exp cenv) (compile-open-code exp target linkage cenv))` を呼ぶ。
- `spread-arguments`、`compile-open-code-binary`、`compile-open-code-multi`、`compile-open-code` のすべてに `cenv` を渡す。
- `all-regs` に `arg1`, `arg2` を含める（`'(env proc val argl continue arg1 arg2)`）。

## 問題文の例の翻訳結果

`(lambda (+ * a b x y) (+ (* a x) (* b y)))` を翻訳すると、本体では `+` が `(0 0)`、`*` が `(0 1)` として `cenv` に見つかるため、オープンコード命令 `(op +)` / `(op *)` は一切生成されず、文面アドレス経由の通常の手続き呼出しになる。

```scheme
entry1
(assign env (op compiled-procedure-env) (reg proc))
(assign env (op extend-environment) (const (+ * a b x y)) (reg argl) (reg env))
(assign proc (op lexical-address-lookup) (const (0 0)) (reg env)) ; +
(save continue)
(save proc)
(save env)
(assign proc (op lexical-address-lookup) (const (0 1)) (reg env)) ; *
(assign val (op lexical-address-lookup) (const (0 5)) (reg env))  ; y
(assign argl (op list) (reg val))
(assign val (op lexical-address-lookup) (const (0 3)) (reg env))  ; b
(assign argl (op cons) (reg val) (reg argl))
...
```

## 動作確認

[noza.rkt](./noza.rkt) で生成コードの検査とレジスタ計算機での実行を確認した。

```sh
racket Chap5/5.44/noza.rkt
```

- `no-open-code-plus` / `no-open-code-mul`：`(lambda (+ * a b x y) (+ (* a x) (* b y)))` に `(op +)` / `(op *)` が生成されないこと
- `open-code-plus` / `open-code-mul`：`(lambda (a b x y) (+ (* a x) (* b y)))` には `(op +)` / `(op *)` が生成されること
- `normal-open-code`：再束縛なしの `(+ (* 2 3) (* 4 5))` → `26`
- `rebound-linear-combination`：線形結合手続きに 2 次元ベクトル用の `+vec` / `*vec` を渡して計算 → `(17 . 26)`
- `partial-rebind-no-plus` / `partial-rebind-has-mul` / `partial-rebind-eval`：`+` のみ再束縛したとき `+` は通常呼出し、`*` はオープンコードのまま動作 → `8`
- `internal-define-rebind`：内部 `define` で `+` を再束縛した場合も `scan-out-defines` 経由で `cenv` に載り、正しく再束縛先が呼ばれること → `12`
