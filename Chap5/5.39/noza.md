# 問題 5.39

## 実行時環境 `env` の構造と文面アドレスの対応

実行時環境 `env` は [noza-evaluator-support.rkt](../0.0/noza-evaluator-support.rkt) で定義されている通り、**フレームのリスト**であり、各フレームは **`(変数のリスト . 値のリスト)`** の対で構成されている。文面アドレスを導入しても、実行時環境のデータ構造自体は変更する必要がない。

本文 5.5.6 の例における式 `<e1>` 評価時の `env` は、内側から外側にフレームが並んだ次の構造になっている。

```scheme
(
  ((y z)       . (60 30))         ; フレーム 0 (現在地)   : car=変数リスト, cdr=値リスト
  ((a b c d e) . (1 2 3 4 5))     ; フレーム 1 (1つ外側)
  ((x y)       . (3 4))           ; フレーム 2 (2つ外側)
  ((car cdr + ...) . (...))       ; フレーム 3 (大域環境)
)
```

文面アドレス `(frame-number displacement-number)`（どちらも 0 始まり）は、この構造に対して次のように対応する。

1. `env` を `enclosing-environment`（`cdr`）で `frame-number` 回たどり、`first-frame`（`car`）で対象フレームを取得する。
2. そのフレームの変数リスト（`car`）は参照せず、`frame-values`（`cdr`）を `displacement-number` 回 `cdr` して目的の位置のペア（セル）にたどり着く。

たとえば `(2 0)` なら、2 回外側にたどってフレーム 2 `((x y) . (3 4))` を取り、その値リスト `(3 4)` を 0 回 `cdr` した先頭セル `(3 4)` の `car` である `3` を得る。

## 実装

`lexical-address-lookup` と `lexical-address-set!` の両方で「対象の値を `car` に持つペア（セル）」までたどり着く処理が共通するため、`lexical-address-cell` として切り出した（[noza.rkt](./noza.rkt)）。

```scheme
(define (get-frame env frame-num)
  (cond ((eq? env the-empty-environment)
         (error "Frame out of range -- LEXICAL-ADDRESS" frame-num))
        ((= frame-num 0)
         (first-frame env))
        (else
         (get-frame (enclosing-environment env) (- frame-num 1)))))

(define (get-value-cell vals displacement-num)
  (cond ((null? vals)
         (error "Displacement out of range -- LEXICAL-ADDRESS" displacement-num))
        ((= displacement-num 0)
         vals)
        (else
         (get-value-cell (cdr vals) (- displacement-num 1)))))

(define (lexical-address-cell address env)
  (let ((frame (get-frame env (lexical-address-frame address))))
    (get-value-cell (frame-values frame)
                    (lexical-address-displacement address))))

(define (lexical-address-lookup address env)
  (let ((val (car (lexical-address-cell address env))))
    (if (eq? val '*unassigned*)
        (error "Unassigned variable -- LEXICAL-ADDRESS-LOOKUP" address)
        val)))

(define (lexical-address-set! address val env)
  (set-car! (lexical-address-cell address env) val)
  'ok)
```

- `lexical-address-lookup` は取得した値が `'*unassigned*` の場合にエラーを発生させる（問題 5.43 の内部定義の掃き出しで未初期化変数の参照を検出するため）。
- `lexical-address-set!` は `set-variable-value!` の引数順 `(var val env)` に合わせて `(address val env)` とし、対象セルの `car` を `set-car!` で書き換える。

## 動作確認

```sh
racket Chap5/5.39/noza.rkt
```

- 3 段フレームの環境に対して、`(0 0)`, `(0 1)`, `(1 2)`, `(2 0)`, `(2 1)` の参照が正しく行えること
- `lexical-address-set!` で `(2 0)` や `(0 0)` を更新した際、同名変数 `y` を持つ別フレームへ影響しないこと
- `'*unassigned*` を参照するとエラーになり、`lexical-address-set!` で初期化すれば参照できること

のすべてを確認した。
