# 問題 5.35

図5.18の命令列に対応する式は、次の手続き定義である。ラベルの番号は翻訳時の生成順に依存する。

```scheme
(define (f x)
  (+ x (g (+ x 2))))
```

## 定義名と仮パラメタ

命令列の最後で、作成した手続きを変数 `f` に登録している。

```scheme
(perform (op define-variable!) (const f) (reg val) (reg env))
```

また、手続きの入り口では、仮パラメタのリスト `(x)` と実引数のリストで環境を拡張している。

```scheme
(assign env
        (op extend-environment) (const (x)) (reg argl) (reg env))
```

したがって、元の式は `(define (f x) ...)` の形になる。

## 本体の読み取り

最初に `+` を探索して `proc` に入れ、後の呼出しに備えて保存している。これが本体の外側の演算子である。

```scheme
(assign proc (op lookup-variable-value) (const +) (reg env))
(save continue)
(save proc)
(save env)
```

その後で `g` を探索し、それも保存した後、さらに内側の `+` を探索する。内側の加算の引数リストは、先に `2` を入れ、次に `x` の値を先頭へ追加して構成している。

```scheme
(assign proc (op lookup-variable-value) (const g) (reg env))
(save proc)
(assign proc (op lookup-variable-value) (const +) (reg env))
(assign val (const 2))
(assign argl (op list) (reg val))
(assign val (op lookup-variable-value) (const x) (reg env))
(assign argl (op cons) (reg val) (reg argl))
```

これは `(+ x 2)` の翻訳である。被演算子の評価順序は右から左だが、構成する引数リストの順序は元の式と一致する。

`after-call17` では、この加算結果だけを含む引数リストを作り、保存していた `g` を回復して呼び出す。したがって、この部分は `(g (+ x 2))` になる。

`after-call20` では、`g` の結果を引数リストに入れ、元の環境を回復して `x` を探索し、その値をリストの先頭へ追加する。

```scheme
(assign argl (op list) (reg val))
(restore env)
(assign val (op lookup-variable-value) (const x) (reg env))
(assign argl (op cons) (reg val) (reg argl))
(restore proc)
(restore continue)
```

ここで外側の `+` を回復して呼び出すので、本体全体は `(+ x (g (+ x 2)))` となる。

## 保存するレジスタの意味

- 外側の `proc`：内側の加算や `g` の呼出しが終わった後、外側の `+` を呼び出すために保存する。
- 内側の `proc`：`(+ x 2)` の評価が終わった後、`g` を呼び出すために保存する。
- `env`：内側の手続き呼出しで変更される可能性があり、その後で元の `x` を探索するために保存する。
- `continue`：途中の手続き呼出しで変更される可能性があり、最終的に `f` の呼出し元へ結果を返すために保存する。

最後の外側の加算は手続き本体の末尾にある。翻訳済み手続きを呼ぶ枝では `continue` を新たに設定せず直接飛び、基本手続きの枝では結果を `val` に入れて `(goto (reg continue))` で戻る。どちらも本体の結果をそのまま呼出し元へ返す構造になっている。
