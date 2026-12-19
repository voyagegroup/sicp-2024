# 問題 5.43

問題 5.42 の翻訳器（文面アドレス対応）を拡張し、手続き本体を翻訳する前に内部定義を掃き出す（`scan-out-defines`）ようにした（[noza-translator.rkt](./noza-translator.rkt)）。

## なぜ文面アドレスに内部定義の掃き出しが必要か

内部 `define` がそのまま残っていると、実行時に `define-variable!` が現在のフレームへ新しい変数を追加するため、翻訳時環境 `cenv` のフレーム構成と実行時環境のフレーム構成がずれて文面アドレスが壊れる。

内部定義を 4.1.6 節（問題 4.16）と同じく `let`（＝`lambda` 組合せ）と `set!` に変換しておけば、内部変数も通常の `lambda` 仮引数として `cenv` に登録され、`lexical-address-lookup` / `lexical-address-set!` で正しく扱えるようになる。また、問題 5.39 で実装した `'*unassigned*` チェックもここで機能する。

## 変更点

### 1. `let` 式のサポート追加

翻訳器の `compile` には元々 `let` の振り分けがないため、`let->combination` を追加して `compile` から振り分けるようにした。

```scheme
(define (make-lambda parameters body)
  (cons 'lambda (cons parameters body)))

(define (let? exp) (tagged-list? exp 'let))
(define (let-bindings exp) (cadr exp))
(define (let-body exp) (cddr exp))
(define (let->combination exp)
  (let ((vars (map car (let-bindings exp)))
        (vals (map cadr (let-bindings exp))))
    (cons (make-lambda vars (let-body exp)) vals)))
```

### 2. `scan-out-defines` の実装

手続き本体を内部定義とそれ以外の式に分け、内部定義が存在する場合のみ `let`（初期値 `'*unassigned*`）＋ `set!` の形へ変換する。内部定義がない場合は元の `body` をそのまま返すことで、変換後の内側 `lambda` で無限再帰になるのを防ぐ。

```scheme
(define (scan-out-defines body)
  (define (split exps defs rest)
    (cond ((null? exps)
           (cons (reverse defs) (reverse rest)))
          ((definition? (car exps))
           (split (cdr exps) (cons (car exps) defs) rest))
          (else
           (split (cdr exps) defs (cons (car exps) rest)))))
  (let* ((splitted (split body '() '()))
         (defs (car splitted))
         (rest (cdr splitted)))
    (if (null? defs)
        body
        (let ((bindings
               (map (lambda (def)
                      (list (definition-variable def) ''*unassigned*))
                    defs))
              (sets
               (map (lambda (def)
                      (list 'set! (definition-variable def) (definition-value def)))
                    defs)))
          (list (cons 'let (cons bindings (append sets rest))))))))
```

### 3. `compile-lambda-body` への組み込み

手続き本体を `compile-sequence` に渡す直前で `scan-out-defines` を適用する。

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
     (compile-sequence (scan-out-defines (lambda-body exp))
                       'val
                       'return
                       (extend-compile-time-env formals cenv)))))
```

## 動作確認

[noza.rkt](./noza.rkt) を実行し、変換結果とレジスタ計算機上での動作を確認した。

```sh
racket Chap5/5.43/noza.rkt
```

- `scan-out-no-defines`：内部定義がない本体はそのまま返る
- `scan-out-with-defines`：内部定義が `(let ((u '*unassigned*) (v '*unassigned*)) (set! u ...) (set! v ...) ...)` に変換される
- `internal-defines-basic`：内部定義を持つ手続きが文面アドレスで正しく計算される → `19`
- `mutual-recursion-even` / `mutual-recursion-odd`：相互再帰する内部定義 `even?` / `odd?` → `#t`, `#f`
- `iterative-factorial`：内部定義 `iter` を持つ反復的 `factorial`（`(factorial 5)`）→ `120`
- `unassigned-internal-define`：初期化前の内部変数 `v` を参照すると `Unassigned variable -- LEXICAL-ADDRESS-LOOKUP (0 1)` エラーになる（問題 5.39 との連携）
