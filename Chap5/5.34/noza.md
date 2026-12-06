# 問題 5.34

`noza.rkt` で反復版の階乗手続きを翻訳し、命令列を表示する。

```sh
# Chap5 から実行
racket 5.34/noza.rkt
```

生成結果は `noza-output.txt` に記録した。以下のラベル名はこの出力に対応する。

## 定義と最初の呼出し

外側の定義を実行すると、入り口 `entry1` と定義時の環境を持つ手続きが `factorial` に登録される。本体はこの時点では実行されない。

`factorial` を呼び出すと、`entry1` で引数 `n` の環境を作り、その環境を保持する内部手続き `iter` を構成する。`iter` の入り口は `entry3` で、引数は `product` と `counter` である。`iter` からの `n` の探索は、保持した外側の環境へ進む。

`iter` を登録した後、`(iter 1 1)` を実行する。この呼出しは `factorial` の最後の式なので、元の `continue` を引き継いで `iter` に直接飛ぶ。

## iter の反復

`entry3` では引数を束縛した後、`(> counter n)` を計算する。述語の評価前に保存した `env` と `continue` は、分岐を選ぶ前に回復される。

条件が真なら `product` を `val` に入れて、`continue` が指す呼出し元へ戻る。

条件が偽なら、次の `iter` の引数を準備する。被演算子の評価は右から左なので、先に `(+ counter 1)`、次に `(* counter product)` を計算する。引数リストの最終的な順序は `(新しいproduct 新しいcounter)` になる。

この準備中は一時的な退避を行うが、次の `iter` に飛ぶまでにすべて回復する。生成コードの末尾は次のようになる。

```scheme
after-call13
  (restore argl)
  (assign argl (op cons) (reg val) (reg argl))
  (restore proc)
  (restore continue)
  (test (op primitive-procedure?) (reg proc))
  (branch (label primitive-branch17))
compiled-branch18
  (assign val (op compiled-procedure-entry) (reg proc))
  (goto (reg val))
```

`env` も、先の `(+ counter 1)` の計算後に回復済みである。`compiled-branch18` は、`continue` を今回の呼出し専用の戻り先に変更せず、次の `iter` の入り口へ飛ぶ。標的 `val`、接続 `return` の末尾呼出しとして翻訳されている。

## 再帰版との本質的な違い

再帰版では、再帰呼出しから戻った後に掛け算を行う必要がある。そのため、再帰呼出し用の戻り先を設定し、外側の掛け算の手続きや引数リストなどをスタックに残した状態で次の呼出しへ進む。保存した値は再帰呼出しが終わるまで回復できず、最大スタック深さは `n` に比例する。

反復版では、次の `iter` を呼び出した後に今回の `iter` が行う仕事はない。引数の準備に使った退避をすべて回復してから、同じ最終的な戻り先を引き継いで次の呼出しへ進む。そのため、反復ごとに保存値が積み残されず、必要な最大スタック深さは反復回数に依存しない。

重要なのは `save` が存在しないことではなく、次の反復へ進むときに未回復の退避が増えないことである。これは制御用スタックについての説明であり、環境フレームなどのメモリ管理は別の話である。

今回は翻訳器で命令列を生成し、制御経路を確認した。生成コードをレジスタ計算機で実行してスタック統計を測定したものではない。
