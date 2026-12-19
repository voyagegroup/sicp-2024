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
           (list 'cons cons)
           (list '= =)
           (list '* *)
           (list '- -)
           (list '+ +)))
         (machine
          (make-machine
           '(env proc val argl continue arg1 arg2)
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

; 生成コードに指定の演算 (op <name>) が含まれるかを調べるヘルパー
(define (contains-op? stmts op-name)
  (cond ((null? stmts) false)
        ((and (pair? (car stmts))
              (memq 'op (flatten (car stmts)))
              (contains-pair? (car stmts) (list 'op op-name)))
         true)
        (else (contains-op? (cdr stmts) op-name))))

(define (flatten tree)
  (cond ((null? tree) '())
        ((pair? tree) (append (flatten (car tree)) (flatten (cdr tree))))
        (else (list tree))))

(define (contains-pair? tree target)
  (cond ((equal? tree target) true)
        ((pair? tree)
         (or (contains-pair? (car tree) target)
             (contains-pair? (cdr tree) target)))
        (else false)))

; 問題文の例: (lambda (+ * a b x y) (+ (* a x) (* b y)))
(define linear-comb-exp
  '(lambda (+ * a b x y) (+ (* a x) (* b y))))

(let ((stmts (statements (compile linear-comb-exp 'val 'next empty-compile-time-env))))
  (display "=== Generated code for (lambda (+ * a b x y) (+ (* a x) (* b y))) ===")
  (newline)
  (for-each (lambda (inst) (write inst) (newline)) stmts)
  (newline)
  ; 再束縛されているため (op +) や (op *) のオープンコード命令は生成されないこと
  (check 'no-open-code-plus (contains-op? stmts '+) false)
  (check 'no-open-code-mul  (contains-op? stmts '*) false))

; 通常の式ではオープンコード命令が生成されること
(let ((stmts (statements (compile '(lambda (a b x y) (+ (* a x) (* b y)))
                                  'val 'next empty-compile-time-env))))
  (check 'open-code-plus (contains-op? stmts '+) true)
  (check 'open-code-mul  (contains-op? stmts '*) true))

; 1. 通常のオープンコード演算（再束縛なし）
(check-run 'normal-open-code
           '(+ (* 2 3) (* 4 5))
           26)

; 2. 問題文の線形結合を 2次元ベクトル (pair) の加算・スカラー乗算で呼び出す
(check-run 'rebound-linear-combination
           '(begin
              (define (+vec v1 v2)
                (cons (+ (car v1) (car v2))
                      (+ (cdr v1) (cdr v2))))
              (define (*vec k v)
                (cons (* k (car v))
                      (* k (cdr v))))
              (define linear-comb
                (lambda (+ * a b x y) (+ (* a x) (* b y))))
              (linear-comb +vec *vec 2 3 (cons 1 4) (cons 5 6)))
           '(17 . 26))

; 3. 片方 (+ のみ) を再束縛した場合: + は通常呼出し、* はオープンコードのまま動作
(let ((stmts (statements (compile '(lambda (+ a b) (+ (* a 2) (* b 3)))
                                  'val 'next empty-compile-time-env))))
  (check 'partial-rebind-no-plus (contains-op? stmts '+) false)
  (check 'partial-rebind-has-mul (contains-op? stmts '*) true))

(check-run 'partial-rebind-eval
           '((lambda (+ a b) (+ (* a 2) (* b 3)))
             (lambda (u v) (- u v))
             10
             4)
           8)

; 4. 内部 define による再束縛（5.43 の scan-out-defines との連携）
(check-run 'internal-define-rebind
           '((lambda (x y)
               (define (+ a b) (* a b))
               (+ x y))
             3 4)
           12)
