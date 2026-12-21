変更の肝としては、compile-open-codeで、翻訳時環境の中にオープンコードの演算子があればそれを利用し、

そうでなければ今までのオープンコード翻訳を利用する。

```scheme
(define (compile-open-code exp target linkage ctenv)
  (if (eq? (find-variable (car exp) ctenv) 'not-found)
      (let ((binary (if (memq (car exp) '(+ *))
                        (->binary-combination exp)
                        exp)))
        (end-with-linkage
         linkage
         (append-instruction-sequences
          (spread-arguments (cdr binary) ctenv)
          (make-instruction-sequence
           '(arg1 arg2) (list target)
           `((assign ,target (op ,(car binary)) (reg arg1) (reg arg2)))))))
      (compile-application exp target linkage ctenv)))
```