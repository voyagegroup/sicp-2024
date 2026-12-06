# 問題 5.36

## 元の評価順序と、それを決める場所

元の翻訳器は、演算子を評価した後、被演算子を右から左へ評価する命令列を生成する。この順序は `construct-arglist` の次の処理で決まる。

```scheme
(let ((operand-codes (reverse operand-codes)))
  ...)
```

`compile-application` が渡した被演算子のコード列を逆順にしてから連結することで、実行時の評価を右から左にする。これは翻訳時にコード列のリストを逆転する処理である。

評価した値を `cons` で `argl` の先頭に加えるので、最終的な引数リストは元の式の左から右の順序になる。例えば `(f a b)` は `b`、`a` の順に評価し、リストは `(bの値)`、`(aの値 bの値)` と変化する。

## 左から右へ評価する実装

この問題用の `noza-translator.rkt` は共通翻訳器を複製したもので、読み込みパスと `construct-arglist` だけを変更した。共通の翻訳器自体は変更していない。

変更の方針は次のとおりである。

1. 翻訳時に `operand-codes` を逆転せず、元の順序で連結する。
2. 最初の被演算子の値で `argl` を初期化する。
3. 残りの値は、既存の `code-to-get-rest-args` で先頭へ追加する。
4. 最後に実行時の機械演算 `reverse` で `argl` を逆転する。

```scheme
(define (construct-arglist operand-codes)
  (if (null? operand-codes)
      (make-instruction-sequence '() '(argl)
       '((assign argl (const ()))))
      (let ((code-to-get-first-arg
             (append-instruction-sequences
              (car operand-codes)
              (make-instruction-sequence '(val) '(argl)
               '((assign argl (op list) (reg val)))))))
        (if (null? (cdr operand-codes))
            code-to-get-first-arg
            (append-instruction-sequences
             (preserving '(env)
              code-to-get-first-arg
              (code-to-get-rest-args (cdr operand-codes)))
             (make-instruction-sequence '(argl) '(argl)
              '((assign argl (op reverse) (reg argl)))))))))
```

引数が0個なら空リストを作り、1個なら逆転は不要である。2個以上なら、全被演算子の評価後に次を実行する。

```scheme
(assign argl (op reverse) (reg argl))
```

この命令は `argl` を必要とし、`argl` を修正する。実行する計算機には、機械演算 `reverse` の登録が必要になる。

元の実装の `reverse` は翻訳時にコードの並びを変えるのに対し、変更後の `reverse` は実行時に引数の値の並びを戻す。別の段階で行う処理である。

`preserving` は引き続き、残りの被演算子が使う `env` と、構成途中の `argl` を必要に応じて保存する。入れ子の手続き呼出しでも、外側の引数リストを失わない。

## 引数リストの変化

`(f a b c)` の被演算子を左から右へ評価すると、次の順にリストができる。

```text
a を評価して list → (aの値)
b を評価して cons → (bの値 aの値)
c を評価して cons → (cの値 bの値 aの値)
最後に reverse    → (aの値 bの値 cの値)
```

評価順序を変えても、手続きへ渡す引数の位置は変わらない。

## 効率と他のアプローチ

以下は引数リストの構成にかかるコストであり、被演算子自体の計算やレジスタ保存のコストは含めない。引数の個数を `k` とする。

| 方法 | 構成コスト | 特徴 |
|---|---|---|
| 元の右から左＋先頭への `cons` | O(k) | 最後の逆転が不要 |
| 左から右＋先頭への `cons`＋最後の `reverse` | O(k) | 実行時の走査と、通常の `reverse` による新しいリストの確保が増える |
| 左から右＋毎回 `append` | O(k²) | 毎回それまでのリストをたどってコピーする |
| 左から右＋末尾ポインタ＋`set-cdr!` | O(k) | 末尾を保持し、追加ごとに1個のペアをつなぐ。追加の状態管理が必要 |

`append` 方式では、新しい値を次のように追加できる。ただし、コピーする長さが累積する。

```scheme
(append argl (list val))
```

`list` だけで `(list argl val)` とすると、元のリストが1要素として入れ子になる。また、`cons` の引数を逆にした `(cons argl val)` も末尾への追加にはならない。

末尾ポインタ方式では、値 `a` のペアを末尾ポインタが指しているとき、新しい値 `b` のペアを作り、末尾の `cdr` を変更してつなぐ。

```text
変更前
argl ──→ [ a | 空 ]
           ↑
tail ──────┘

変更後
argl ──→ [ a | ・ ] ──→ [ b | 空 ]
                          ↑
tail ─────────────────────┘
```

この方式を翻訳器へ導入する場合は、末尾用レジスタ、空リストの場合の処理、入れ子の呼出し中の末尾ポインタの退避・回復も必要になる。最後の逆転は省けるが、実装が増えるため、今回は `cons` と最後の `reverse` を採用した。

なお、評価順序の変更によって必要な保存対象も変化し得る。5.33では `argl` と `env` の保存が入れ替わったように、個々の式の効率は最後の逆転以外にも左右される。

## 動作確認

`noza.rkt` は生成コードの表示と、レジスタ計算機での実行確認を行う。実行用の機械演算に `reverse` も登録している。

```sh
# Chap5 から実行
racket 5.36/noza.rkt
```

次の6件で期待値との一致を確認した。

- 引数なしの手続き呼出し → `42`
- 引数1個の手続き呼出し → `7`
- `(cons 'a 'b)` → `(a . b)`：引数の位置を維持
- `(- 10 3 2)` → `5`：引数3個の順序を維持
- 引数に入れ子の手続き呼出しがある式 → `(3 . 7)`
- 共有変数を更新する2個の被演算子 → `(1 . 2)`：左から右の評価を確認

最後の確認では、初期値0の変数を各被演算子で1増やし、その値を返す。先に評価した側が1、後の側が2になるため、値の並びから評価順序を確認できる。
