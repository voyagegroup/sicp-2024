#lang sicp

(#%require "noza-translator.rkt"
           (file "../0.0/noza.rkt")
           (file "../0.0/noza-evaluator-support.rkt"))

; 5.39 の文面アドレス演算
(define (lexical-address-frame address) (car address))
(define (lexical-address-displacement address) (cadr address))
(define (enclosing-environment env) (cdr env))
(define (first-frame env) (car env))
(define (frame-values frame) (cdr frame))

(define (get-frame env frame-num)
  (cond ((null? env)
         (error "Frame out of range -- LEXICAL-ADDRESS" frame-num))
        ((= frame-num 0)
         (first-frame env))
        (else
         (get-frame (enclosing-environment env) (- frame-num 1)))))

(define (get-value-cell vals displacement-num)
  (cond ((null? vals)
         (error "Displacement out of range -- LEXICAL-ADDRESS" displacement-num))
        ((= displacement-num 0)
         vals)
        (else
         (get-value-cell (cdr vals) (- displacement-num 1)))))

(define (lexical-address-cell address env)
  (let ((frame (get-frame env (lexical-address-frame address))))
    (get-value-cell (frame-values frame)
                    (lexical-address-displacement address))))

(define (lexical-address-lookup address env)
  (let ((val (car (lexical-address-cell address env))))
    (if (eq? val '*unassigned*)
        (error "Unassigned variable -- LEXICAL-ADDRESS-LOOKUP" address)
        val)))

(define (lexical-address-set! address val env)
  (set-car! (lexical-address-cell address env) val)
  'ok)

; レジスタ計算機での実行ヘルパー
(define (run exp)
  (let* ((global-env (setup-environment))
         (operations
          (list
           (list 'get-global-environment (lambda () global-env))
           (list 'lookup-variable-value lookup-variable-value)
           (list 'set-variable-value! set-variable-value!)
           (list 'define-variable! define-variable!)
           (list 'extend-environment extend-environment)
           (list 'lexical-address-lookup lexical-address-lookup)
           (list 'lexical-address-set! lexical-address-set!)
           (list 'make-compiled-procedure
                 (lambda (entry env) (list 'compiled-procedure entry env)))
           (list 'compiled-procedure-entry cadr)
           (list 'compiled-procedure-env caddr)
           (list 'primitive-procedure? primitive-procedure?)
           (list 'apply-primitive-procedure apply-primitive-procedure)
           (list 'false? (lambda (value) (eq? value false)))
           (list 'list list)
           (list 'cons cons)))
         (machine
          (make-machine
           '(env proc val argl continue)
           operations
           (cons '(assign env (op get-global-environment))
                 (statements (compile exp 'val 'next empty-compile-time-env))))))
    (start machine)
    (((machine 'get-register) 'val) 'get)))

(define (check name exp expected)
  (let ((actual (run exp)))
    (if (equal? actual expected)
        (begin (display name) (display ": OK (") (write actual) (display ")") (newline))
        (error "Unexpected result" name actual expected))))

; 本文 5.5.6 の入れ子 lambda 組合せ
(define nested-lambda-exp
  '((lambda (x y)
      (lambda (a b c d e)
        ((lambda (y z) (* x y z))
         (* a b x)
         (+ c d x))))
    3
    4))

(display "=== Generated code for nested lambda (5.5.6 example) ===")
(newline)
(for-each (lambda (inst) (write inst) (newline))
          (statements (compile nested-lambda-exp 'val 'next empty-compile-time-env)))
(newline)

; 1. 本文 5.5.6 の入れ子 lambda を適用して確認
; x=3, y_outer=4, a=1, b=2, c=3, d=4, e=5
; y_inner = (* 1 2 3) = 6, z = (+ 3 4 3) = 10 -> (* 3 6 10) = 180
(check 'nested-lambda-eval
       (list nested-lambda-exp 1 2 3 4 5)
       180)

; 2. ローカル変数への set!（外側フレームの x を更新し、シャドーイングされた y は内側だけ変更）
(check 'lexical-set-local
       '((lambda (x y)
           ((lambda (y)
              (set! x 10)
              (set! y 20)
              (cons x y))
            99))
         1 2)
       '(10 . 20))

(check 'lexical-set-outer-preserved
       '((lambda (x y)
           ((lambda (y)
              (set! x 10)
              (set! y 20))
            99)
           (cons x y))
         1 2)
       '(10 . 2))

; 3. 大域変数への set! と、その後のローカル変数参照（env が壊れないことの確認）
(check 'global-set-and-local-ref
       '(begin
          (define g 100)
          ((lambda (x)
             (set! g (+ g x))
             (cons g x))
           5))
       '(105 . 5))
