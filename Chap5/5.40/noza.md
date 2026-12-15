# 問題 5.40

## 翻訳時環境 (`cenv`) の導入

[Chap5/0.0/noza-translator.rkt](../0.0/noza-translator.rkt) をベースに、翻訳時環境（compile-time environment: `cenv`）を維持するよう翻訳系を修正した（[noza-translator.rkt](./noza-translator.rkt)）。

### 翻訳時環境の表現と操作

翻訳時環境は「フレーム（仮パラメタ名のリスト）のリスト」として表現する。

```scheme
(define empty-compile-time-env '())

(define (extend-compile-time-env formals cenv)
  (cons formals cenv))
```

たとえば本文 5.5.6 の入れ子 `lambda` を翻訳するとき、`cenv` は以下のように拡張されていく。

```text
トップレベル             : ()
(lambda (x y) ...)       : ((x y))
(lambda (a b c d e) ...) : ((a b c d e) (x y))
(lambda (y z) ...)       : ((y z) (a b c d e) (x y))
```

### 主な変更点

1. **`compile` と各コード生成器への `cenv` 引数の追加**
   - `compile` のシグネチャを `(compile exp target linkage cenv)` に変更し、トップレベル呼び出しでは `empty-compile-time-env`（`'()`）を渡す。
   - すべてのコード生成器（`compile-self-evaluating`, `compile-quoted`, `compile-variable`, `compile-assignment`, `compile-definition`, `compile-if`, `compile-sequence`, `compile-lambda`, `compile-lambda-body`, `compile-application`）に `cenv` 引数を追加し、内部の再帰呼び出し（`cond->if` を含む）すべてにそのまま引き回す。
   - `compile-definition` では翻訳時環境を拡張しない（トップレベル定義は大域環境に置かれ、翻訳時環境には含めないため）。
2. **`compile-lambda-body` での翻訳時環境の拡張**
   - `lambda` 本体を翻訳する `compile-sequence` 呼び出し時に、仮パラメタ `formals` を `extend-compile-time-env` で先頭に追加した新しい `cenv` を渡す。

```scheme
(define (compile-lambda-body exp proc-entry cenv)
  (let ((formals (lambda-parameters exp)))
    (append-instruction-sequences
     (make-instruction-sequence '(env proc argl) '(env)
                                `(,proc-entry
                                  (assign env (op compiled-procedure-env) (reg proc))
                                  (assign env
                                          (op extend-environment)
                                          (const ,formals)
                                          (reg argl)
                                          (reg env))))
     (compile-sequence (lambda-body exp)
                       'val
                       'return
                       (extend-compile-time-env formals cenv)))))
```

## 動作確認

```sh
racket Chap5/5.40/noza.rkt
```

- `extend-compile-time-env` で 3 段のフレームを積むと `((y z) (a b c d e) (x y))` になること
- 入れ子の `lambda` 式を翻訳した命令列が元の翻訳系（[Chap5/0.0/noza-translator.rkt](../0.0/noza-translator.rkt)）と完全に一致すること
- 入れ子の `lambda`、`factorial`、`set!` + `cond` を含む式がレジスタ計算機上で正しく実行できること

を確認した（問題 5.40 時点では `compile-variable` / `compile-assignment` はまだ `cenv` を参照しないため、生成される命令列自体は元の翻訳系と同一になる）。
