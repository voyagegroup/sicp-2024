#lang sicp

(#%require racket/include)
(#%require (only racket/base file))

(include (file "../5.5.0/ryu/environment.rkt"))


(define test-env
  (extend-environment
   '(x y)
   '(10 20)
   (extend-environment
    '(a b)
    '(100 200)
    the-empty-environment)))

(lexical-address-lookup '(0 0) test-env)
;; → 10

(lexical-address-lookup '(0 1) test-env)
;; → 20

(lexical-address-lookup '(1 0) test-env)
;; → 100

(lexical-address-set! '(0 1) 99 test-env)

(lexical-address-lookup '(0 1) test-env)
;; → 99

;; 最後は意図的にエラーを起こす
(lexical-address-set! '(1 1) '*unassigned* test-env)
(lexical-address-lookup '(1 1) test-env)
;; → Unassigned variable -- LEXICAL-ADDRESS-LOOKUP (1 1)
