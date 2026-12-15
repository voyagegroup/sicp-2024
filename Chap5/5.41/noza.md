# 問題 5.41

## `find-variable` の設計

翻訳時環境 `cenv` はフレーム（変数名のリスト）のリストになっている。`lookup-variable-value` と同じ 2 段階探索（フレーム方向の `env-loop` と、フレーム内の変数方向の `scan`）に、それぞれ 0 始まりのカウンタ `frame-num`・`displacement-num` を持たせることで文面アドレスを求める（[noza.rkt](./noza.rkt)）。

```scheme
(define (make-lexical-address frame displacement)
  (list frame displacement))

(define (find-variable var cenv)
  (define (env-loop frames frame-num)
    (define (scan vars displacement-num)
      (cond ((null? vars)
             (env-loop (cdr frames) (+ frame-num 1)))
            ((eq? var (car vars))
             (make-lexical-address frame-num displacement-num))
            (else
             (scan (cdr vars) (+ displacement-num 1)))))
    (if (null? frames)
        'not-found
        (scan (car frames) 0)))
  (env-loop cenv 0))
```

### ポイント

- **シャドーイング**: 内側のフレーム（`cenv` の先頭）から順に探索し、最初に見つかった位置を返すため、同名の変数が外側にあっても内側の束縛が優先される（例: `((y z) (a b c d e) (x y))` に対する `'y` は `(0 0)`）。
- **未発見時の戻り値**: すべてのフレームを調べ尽くして `frames` が空になった場合は `'not-found` を返す（大域環境にある変数など）。
- **空フレームへの対応**: 引数なしの `(lambda () ...)` によって空のフレーム `()` が途中に含まれても、`scan` の `(null? vars)` で即座に次のフレーム（`(+ frame-num 1)`）へ進むため正しくフレーム数を数えられる。

## 動作確認

```sh
racket Chap5/5.41/noza.rkt
```

- 問題文の例:
  - `(find-variable 'c '((y z) (a b c d e) (x y)))` → `(1 2)`
  - `(find-variable 'x '((y z) (a b c d e) (x y)))` → `(2 0)`
  - `(find-variable 'w '((y z) (a b c d e) (x y)))` → `not-found`
- シャドーイング（`'y` → `(0 0)`）および `<e2>` の環境 `'((a b c d e) (x y))` での探索
- 空の翻訳時環境 `'()` および空フレームを含む環境 `'(() (a b) () (x))` での探索

のすべてを確認した。
