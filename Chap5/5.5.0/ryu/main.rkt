#lang sicp

(#%require racket/include)

(include "compiler.rkt")
(include "syntax.rkt")

(define (show-code exp)
  (for-each
   (lambda (instruction)
     (display instruction)
     (newline))
   (statements (compile exp 'val 'next '()))))

(display "=== 入れ子のlambda ===")
(newline)

(show-code
 '(lambda (x y)
    (lambda (a b)
      (lambda (z)
        (+ x z)))))

(display "=== 兄弟のlambda ===")
(newline)

(show-code
 '(lambda (x)
    (lambda (a) a)
    (lambda (b) b)))