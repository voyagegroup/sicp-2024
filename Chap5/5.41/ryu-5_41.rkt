#lang sicp

(#%require racket/include)
(#%require (only racket/base file))

(include (file "../5.5.0/ryu/compiler.rkt"))
(include (file "../5.5.0/ryu/syntax.rkt"))

(find-variable 'c '((y z) (a b c d e) (x y)))
;; → (1 2)

(find-variable 'x '((y z) (a b c d e) (x y)))
;; → (2 0)

(find-variable 'w '((y z) (a b c d e) (x y)))
;; → not-found

(find-variable 'y '((y z) (a b c d e) (x y)))
;; → (0 0)

(find-variable 'x '())
;; → not-found