#lang sicp

(#%require (only racket/base with-handlers exn:fail? exn-message)
           "noza-translator.rkt"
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

(define (check name actual expected)
  (if (equal? actual expected)
      (begin (display name) (display ": OK (") (write actual) (display ")") (newline))
      (error "Unexpected result" name actual expected)))

(define (check-run name exp expected)
  (check name (run exp) expected))

(define (check-run-error name exp)
  (let ((raised
         (with-handlers ((exn:fail? (lambda (e) (exn-message e))))
           (run exp)
           false)))
    (if raised
        (begin (display name) (display ": OK (error: ") (display raised) (display ")") (newline))
        (error "Expected error, but succeeded" name))))

; 1. scan-out-defines の変換結果の確認
(check 'scan-out-no-defines
       (scan-out-defines '((+ x 1)))
       '((+ x 1)))

(check 'scan-out-with-defines
       (scan-out-defines '((define u (+ a 1))
                           (define v (* b 2))
                           (+ u v)))
       '((let ((u '*unassigned*)
               (v '*unassigned*))
           (set! u (+ a 1))
           (set! v (* b 2))
           (+ u v))))

; 2. 内部定義を持つ手続きが文面アドレスで正しく動作すること
(check-run 'internal-defines-basic
           '((lambda (a b)
               (define u (+ a 1))
               (define v (* b 2))
               (+ u v a b))
             3 4)
           19)

; 3. 相互再帰の内部定義（4.1.6 節の even? / odd?）
(check-run 'mutual-recursion-even
           '(begin
              (define (f x)
                (define (even? n)
                  (if (= n 0)
                      true
                      (odd? (- n 1))))
                (define (odd? n)
                  (if (= n 0)
                      false
                      (even? (- n 1))))
                (even? x))
              (f 6))
           true)

(check-run 'mutual-recursion-odd
           '(begin
              (define (f x)
                (define (even? n)
                  (if (= n 0)
                      true
                      (odd? (- n 1))))
                (define (odd? n)
                  (if (= n 0)
                      false
                      (even? (- n 1))))
                (even? x))
              (f 5))
           false)

; 4. 内部定義を含む反復的 factorial（問題 5.34 の例）
(check-run 'iterative-factorial
           '(begin
              (define (factorial n)
                (define (iter product counter)
                  (if (> counter n)
                      product
                      (iter (* counter product) (+ counter 1))))
                (iter 1 1))
              (factorial 5))
           120)

; 5. 初期化前の内部変数を参照すると *unassigned* エラーになること（5.39 との連携）
(check-run-error 'unassigned-internal-define
                 '((lambda (a)
                     (define u (+ v 1))
                     (define v (+ a 2))
                     u)
                   10))
