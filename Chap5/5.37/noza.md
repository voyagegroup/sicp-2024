# 問題 5.37

## `preserving` の修正

元の `preserving` は、`seq2` がそのレジスタを必要とし（`needs-register?`）、かつ `seq1` がそのレジスタを修正する（`modifies-register?`）場合にのみ `save` と `restore` を生成する。

この条件分岐を取り除き、`regs` が空でない限りすべての指定レジスタに対して常に `save` と `restore` を生成するように変更した（[noza-translator.rkt](./noza-translator.rkt)）。

```scheme
(define (preserving regs seq1 seq2)
  (if (null? regs)
      (append-instruction-sequences seq1 seq2)
      (let ((first-reg (car regs)))
        (preserving (cdr regs)
                    (make-instruction-sequence
                     (list-union (list first-reg)
                                 (registers-needed seq1))
                     (list-difference (registers-modified seq1)
                                      (list first-reg))
                     (append `((save ,first-reg))
                             (statements seq1)
                             `((restore ,first-reg))))
                    seq2))))
```

## `(+ 1 2)` の翻訳結果の比較

`(+ 1 2)` を標的 `val`、接続 `next` で翻訳した結果を比較する（[noza.rkt](./noza.rkt)）。

```sh
racket Chap5/5.37/noza.rkt
```

### 元の `preserving`（`save` / `restore` は 0 組）

```scheme
(assign proc (op lookup-variable-value) (const +) (reg env))
(assign val (const 2))
(assign argl (op list) (reg val))
(assign val (const 1))
(assign argl (op cons) (reg val) (reg argl))
(test (op primitive-procedure?) (reg proc))
(branch (label primitive-branch1))
compiled-branch2
(assign continue (label after-call3))
(assign val (op compiled-procedure-entry) (reg proc))
(goto (reg val))
primitive-branch1
(assign val (op apply-primitive-procedure) (reg proc) (reg argl))
after-call3
```

### 常に `save` / `restore` を生成する `preserving`（`save` / `restore` は 10 組・20 命令）

```scheme
(save continue)
(save env)
(save continue)
(assign proc (op lookup-variable-value) (const +) (reg env))
(restore continue)
(restore env)
(restore continue)
(save continue)
(save proc)
(save env)
(save continue)
(assign val (const 2))
(restore continue)
(assign argl (op list) (reg val))
(restore env)
(save argl)
(save continue)
(assign val (const 1))
(restore continue)
(restore argl)
(assign argl (op cons) (reg val) (reg argl))
(restore proc)
(restore continue)
(test (op primitive-procedure?) (reg proc))
(branch (label primitive-branch1))
compiled-branch2
(assign continue (label after-call3))
(assign val (op compiled-procedure-entry) (reg proc))
(goto (reg val))
primitive-branch1
(save continue)
(assign val (op apply-primitive-procedure) (reg proc) (reg argl))
(restore continue)
after-call3
```

## 不要なスタック演算とその理由

修正版で追加された 10 組の `save` / `restore` は、いずれも元の `preserving` が「`seq1` が修正するか」と「`seq2` が必要とするか」を調べることで省略できていた。

| レジスタ | 出現箇所（組数） | 生成元の `preserving` | 元の `preserving` で不要と判断できた理由 |
|---|---|---|---|
| `continue` | 6 組（`+` の探索、引数リスト構築、`2` の評価、`1` の評価、`apply-primitive-procedure` の前後） | `end-with-linkage`, `compile-application` | いずれも単純な `assign` であり `continue` を変更しない。さらに `linkage` が `next` のため、後続の接続コードでも `continue` を必要としない。 |
| `env` | 2 組（`+` の探索の前後、`2` の評価〜`argl` 初期化の前後） | `compile-application`, `construct-arglist` | 変数探索も定数代入も `env` を参照するのみで変更しない。さらに被演算子が定数 `1`, `2` のため、後続でも `env` を必要としない。 |
| `proc` | 1 組（引数 `2`, `1` の評価と `argl` 構築全体の前後） | `compile-application` | 引数評価が定数の代入と `argl` の操作だけであり、`proc` を変更しない。 |
| `argl` | 1 組（`1` の評価の前後） | `code-to-get-rest-args` | 定数 `1` の評価は `val` だけを変更し、`argl` を変更しない。 |

このように、単純な式であっても翻訳器の各段階で `preserving` が入れ子に呼ばれるため、最適化なしでは大量の不要なスタック操作が生成される（例えば冒頭では `compile-application` と `end-with-linkage` により `continue` が二重に退避されている）。`preserving` が各命令列の `needs` / `modifies` 情報を使って必要なときだけ退避・回復を挿入することで、これらすべてを取り除けている。
