引数をreverseするのをやめた

```
(define (construct-arglist operand-codes)
  (if (null? operand-codes)
      (make-instruction-sequence
       '() '(argl) '((assign argl (const ()))))
      (let ((code-to-get-first-arg
             (append-instruction-sequences
              (car operand-codes)
              (make-instruction-sequence
               '(val) '(argl)
               '((assign argl (op list) (reg val)))))))
        (if (null? (cdr operand-codes))
            code-to-get-first-arg
            (preserving '(env)
                        code-to-get-first-arg
                        (code-to-get-rest-args (cdr operand-codes)))))))
```

adjoin-argでappendして繋ぐようにした。

appendは元のリストを書き換えないため、前のリストを再作成して後のリストに繋げる。

つまり、前のリストを作成するステップが前のリストの要素の数分だけかかる。その分こちらが非効率。

```
(define (adjoin-arg arg arglist)
  (append arglist (list arg)))

;; 残りの引数の評価コードを連結し、既にあるarglを必要に応じて保存する。
(define (code-to-get-rest-args operand-codes)
  (let ((code-for-next-arg
         (preserving
          '(argl)
          (car operand-codes)
          (make-instruction-sequence
           '(val argl) '(argl)
           '((assign argl (op adjoin-arg) (reg val) (reg argl))))))) ;5.36
    (if (null? (cdr operand-codes))
        code-for-next-arg
        (preserving '(env)
                    code-for-next-arg
                    (code-to-get-rest-args (cdr operand-codes))))))
```

