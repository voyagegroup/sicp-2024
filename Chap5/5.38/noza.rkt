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
           (list 'cons cons)
           (list '= =)
           (list '* *)
           (list '- -)
           (list '+ +)))
         (machine
          (make-machine
           '(env proc val argl continue arg1 arg2)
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

(define factorial-def
  '(define (factorial n)
     (if (= n 1)
         1
         (* (factorial (- n 1)) n))))

(define (count-instructions stmts)
  (cond ((null? stmts) 0)
        ((symbol? (car stmts)) (count-instructions (cdr stmts)))
        (else (+ 1 (count-instructions (cdr stmts))))))

(let ((orig-stmts (orig:statements (orig:compile factorial-def 'val 'next)))
      (open-stmts (statements (compile factorial-def 'val 'next))))
  (display "=== Open-coded factorial ===")
  (newline)
  (for-each (lambda (inst) (write inst) (newline)) open-stmts)
  (newline)
  (display "Original instruction count: ")
  (display (count-instructions orig-stmts))
  (newline)
  (display "Open-coded instruction count: ")
  (display (count-instructions open-stmts))
  (newline)
  (newline))

(check 'factorial-5
       '(begin
          (define (factorial n)
            (if (= n 1)
                1
                (* (factorial (- n 1)) n)))
          (factorial 5))
       120)

(check 'factorial-alt-5
       '(begin
          (define (factorial-alt n)
            (if (= n 1)
                1
                (* n (factorial-alt (- n 1)))))
          (factorial-alt 5))
       120)

(check 'nested-open-code
       '(+ (* 2 3) (- 10 4))
       12)

(display "=== Open-coded (+ a b c d) ===")
(newline)
(for-each (lambda (inst) (write inst) (newline))
          (statements (compile '(+ a b c d) 'val 'next)))
(newline)

(check 'plus-0 '(+) 0)
(check 'plus-1 '(+ 42) 42)
(check 'plus-4 '(+ 1 2 3 4) 10)
(check 'mul-0 '(*) 1)
(check 'mul-1 '(* 7) 7)
(check 'mul-4 '(* 2 3 4 5) 120)
(check 'multi-nested
       '(+ 1 (+ 2 3 4) (* 2 3 4) 5)
       39)
(check 'multi-with-calls
       '(begin
          (define (inc x) (+ x 1))
          (+ (inc 1) (inc 2) (inc 3) (inc 4)))
       14)
