#lang sicp

(#%require (prefix orig: (file "../0.0/noza-translator.rkt"))
           "noza-translator.rkt"
           (file "../0.0/noza.rkt")
           (file "../0.0/noza-evaluator-support.rkt"))

(define (run exp)
  (let* ((env (setup-environment))
         (operations
          (list
           (list 'initial-environment (lambda () env))
           (list 'lookup-variable-value lookup-variable-value)
           (list 'set-variable-value! set-variable-value!)
           (list 'define-variable! define-variable!)
           (list 'extend-environment extend-environment)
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
           (cons '(assign env (op initial-environment))
                 (statements (compile exp 'val 'next empty-compile-time-env))))))
    (start machine)
    (((machine 'get-register) 'val) 'get)))

(define (check name actual expected)
  (if (equal? actual expected)
      (begin (display name) (display ": OK (") (write actual) (display ")") (newline))
      (error "Unexpected result" name actual expected)))

; 1. 翻訳時環境の拡張確認
(check 'extend-cenv
       (extend-compile-time-env
        '(y z)
        (extend-compile-time-env
         '(a b c d e)
         (extend-compile-time-env
          '(x y)
          empty-compile-time-env)))
       '((y z) (a b c d e) (x y)))

; 2. 元の翻訳系と同一の命令列が出力されることを確認
(define nested-lambda-exp
  '(((lambda (x y)
       (lambda (a b c d e)
         ((lambda (y z) (* x y z))
          (* a b x)
          (+ c d x))))
     3 4)
    1 2 3 4 5))

(check 'same-statements-as-orig
       (statements (compile nested-lambda-exp 'val 'next empty-compile-time-env))
       (orig:statements (orig:compile nested-lambda-exp 'val 'next)))

; 3. 各種構文 (lambda, if, begin, define, set!, cond, application) の実行確認
; x=3, y=(* 1 2 3)=6, z=(+ 3 4 3)=10 => (* 3 6 10) = 180
(check 'nested-lambda-run
       (run nested-lambda-exp)
       180)

(check 'factorial-5
       (run '(begin
               (define (factorial n)
                 (if (= n 1)
                     1
                     (* n (factorial (- n 1)))))
               (factorial 5)))
       120)

(check 'assignment-and-cond
       (run '(begin
               (define x 10)
               (set! x (+ x 5))
               (cond ((= x 10) 'ten)
                     ((= x 15) 'fifteen)
                     (else 'other))))
       'fifteen)
