#lang sicp

(#%require "noza-translator.rkt"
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
           (list 'cons cons)
           (list 'reverse reverse)))
         (machine
          (make-machine
           '(env proc val argl continue)
           operations
           (cons '(assign env (op initial-environment))
                 (statements (compile exp 'val 'next))))))
    (start machine)
    (((machine 'get-register) 'val) 'get)))

(define (check name exp expected)
  (let ((actual (run exp)))
    (if (equal? actual expected)
        (begin (display name) (display ": ") (write actual) (newline))
        (error "Unexpected result" name actual expected))))

(display "Generated code for (cons 'a 'b):")
(newline)
(for-each (lambda (inst) (write inst) (newline))
          (statements (compile '(cons 'a 'b) 'val 'next)))
(newline)

(check 'no-arguments '((lambda () 42)) 42)
(check 'one-argument '((lambda (x) x) 7) 7)
(check 'argument-order '(cons 'a 'b) '(a . b))
(check 'three-arguments '(- 10 3 2) 5)
(check 'nested-call
       '((lambda (x y) (cons x y)) (+ 1 2) (+ 3 4))
       '(3 . 7))
(check 'left-to-right-effects
       '(begin
          (define x 0)
          (cons (begin (set! x (+ x 1)) x)
                (begin (set! x (+ x 1)) x)))
       '(1 . 2))
