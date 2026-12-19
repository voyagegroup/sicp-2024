# 問題 5.42

問題 5.40 の翻訳器（翻訳時環境 `cenv` を維持）に問題 5.41 の `find-variable` を組み込み、`compile-variable` と `compile-assignment` を文面アドレス命令を出力するように書き換えた（[noza-translator.rkt](./noza-translator.rkt)）。

## `compile-variable` の変更

`(find-variable exp cenv)` で変数を探し、結果によって分岐する。

- **文面アドレス `addr` が見つかった場合**：`lexical-address-lookup` を使って現在の `env` から直接値を取得する（`needs`: `'(env)`, `modifies`: `(list target)`）。
- **`'not-found` の場合（大域環境）**：`(op get-global-environment)` で大域環境を `target` に取得し、`lookup-variable-value` で探索する（`needs`: `'()`, `modifies`: `(list target)`）。`env` を参照も変更もしないため、周囲の `preserving '(env)` による不要な退避を避けられる。

```scheme
(define (compile-variable exp target linkage cenv)
  (let ((addr (find-variable exp cenv)))
    (end-with-linkage
     linkage
     (if (eq? addr 'not-found)
         (make-instruction-sequence
          '()
          (list target)
          `((assign ,target (op get-global-environment))
            (assign ,target
                    (op lookup-variable-value)
                    (const ,exp)
                    (reg ,target))))
         (make-instruction-sequence
          '(env)
          (list target)
          `((assign ,target
                    (op lexical-address-lookup)
                    (const ,addr)
                    (reg env))))))))
```

## `compile-assignment` の変更

代入値 `get-value-code` を `val` に計算したあと、`find-variable` の結果に応じて代入命令を切り替える。

- **文面アドレス `addr` が見つかった場合**：`get-value-code` の前後で `env` を `preserving` で保護し、`lexical-address-set!` を実行する。
- **`'not-found` の場合（大域環境）**：`env` に `(op get-global-environment)` を代入して `set-variable-value!` を実行する。後続命令が `env` を必要とする場合に外側の `preserving '(env)` が自動で退避・回復できるよう、`modifies` に `'env` を明示する（`needs` は `'(val)` のみのため、`get-value-code` との間での `env` 保存は不要）。

```scheme
(define (compile-assignment exp target linkage cenv)
  (let ((var (assignment-variable exp))
        (get-value-code
         (compile (assignment-value exp) 'val 'next cenv)))
    (let ((addr (find-variable var cenv)))
      (end-with-linkage
       linkage
       (if (eq? addr 'not-found)
           (append-instruction-sequences
            get-value-code
            (make-instruction-sequence
             '(val)
             (list 'env target)
             `((assign env (op get-global-environment))
               (perform (op set-variable-value!)
                        (const ,var)
                        (reg val)
                        (reg env))
               (assign ,target (const ok)))))
           (preserving '(env)
                       get-value-code
                       (make-instruction-sequence
                        '(env val)
                        (list target)
                        `((perform (op lexical-address-set!)
                                   (const ,addr)
                                   (reg val)
                                   (reg env))
                          (assign ,target (const ok))))))))))
```

## 本文 5.5.6 の入れ子 `lambda` の翻訳結果

```scheme
((lambda (x y)
   (lambda (a b c d e)
     ((lambda (y z) (* x y z))
      (* a b x)
      (+ c d x))))
 3
 4)
```

最内側 `(* x y z)`（`entry5`、翻訳時環境 `((y z) (a b c d e) (x y))`）の生成コード抜粋：

```scheme
entry5
(assign env (op compiled-procedure-env) (reg proc))
(assign env (op extend-environment) (const (y z)) (reg argl) (reg env))
(assign proc (op get-global-environment))
(assign proc (op lookup-variable-value) (const *) (reg proc))
(assign val (op lexical-address-lookup) (const (0 1)) (reg env)) ; z
(assign argl (op list) (reg val))
(assign val (op lexical-address-lookup) (const (0 0)) (reg env)) ; y
(assign argl (op cons) (reg val) (reg argl))
(assign val (op lexical-address-lookup) (const (2 0)) (reg env)) ; x
(assign argl (op cons) (reg val) (reg argl))
```

また、外側 `(+ c d x)` と `(* a b x)`（翻訳時環境 `((a b c d e) (x y))`）では、`x` が `(1 0)`、`c` が `(0 2)`、`d` が `(0 3)`、`a` が `(0 0)`、`b` が `(0 1)` として参照され、大域変数 `+`, `*` は `get-global-environment` 経由で探索されている。

## 動作確認

レジスタ計算機に `get-global-environment`, `lexical-address-lookup`, `lexical-address-set!` を登録し、[noza.rkt](./noza.rkt) で以下を確認した。

```sh
racket Chap5/5.42/noza.rkt
```

- `nested-lambda-eval`（本文 5.5.6 の入れ子 `lambda` を `(1 2 3 4 5)` に適用）→ `180`
- `lexical-set-local`（外側フレームの `x` と内側フレームの `y` に `set!`）→ `(10 . 20)`
- `lexical-set-outer-preserved`（内側の `y` の `set!` が外側の `y` に影響しないこと）→ `(10 . 2)`
- `global-set-and-local-ref`（大域変数 `g` への `set!` の後にローカル変数 `x` を参照しても `env` が壊れないこと）→ `(105 . 5)`
