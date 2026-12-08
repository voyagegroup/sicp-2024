#lang sicp

(#%require (only racket/base with-handlers exn:fail? exn-message)
           (file "../0.0/noza-evaluator-support.rkt"))

(#%provide make-lexical-address
           lexical-address-frame
           lexical-address-displacement
           lexical-address-lookup
           lexical-address-set!)

; 文面アドレスの表現: (frame-number displacement-number)
(define (make-lexical-address frame displacement)
  (list frame displacement))

(define (lexical-address-frame address)
  (car address))

(define (lexical-address-displacement address)
  (cadr address))

; 実行時環境のアクセス用ヘルパー (Chap5/0.0/noza-evaluator-support.rkt と同じ構造)
(define (enclosing-environment env) (cdr env))
(define (first-frame env) (car env))
(define (frame-values frame) (cdr frame))
(define the-empty-environment '())

; env から frame-num 個外側のフレームを取り出す
(define (get-frame env frame-num)
  (cond ((eq? env the-empty-environment)
         (error "Frame out of range -- LEXICAL-ADDRESS" frame-num))
        ((= frame-num 0)
         (first-frame env))
        (else
         (get-frame (enclosing-environment env) (- frame-num 1)))))

; 値のリスト vals を displacement-num 回 cdr して、目的のペア(セル)を返す
(define (get-value-cell vals displacement-num)
  (cond ((null? vals)
         (error "Displacement out of range -- LEXICAL-ADDRESS" displacement-num))
        ((= displacement-num 0)
         vals)
        (else
         (get-value-cell (cdr vals) (- displacement-num 1)))))

; 文面アドレスに対応する値のペア(セル)を取得する
(define (lexical-address-cell address env)
  (let ((frame (get-frame env (lexical-address-frame address))))
    (get-value-cell (frame-values frame)
                    (lexical-address-displacement address))))

; 問題 5.39: lexical-address-lookup
(define (lexical-address-lookup address env)
  (let ((val (car (lexical-address-cell address env))))
    (if (eq? val '*unassigned*)
        (error "Unassigned variable -- LEXICAL-ADDRESS-LOOKUP" address)
        val)))

; 問題 5.39: lexical-address-set!
(define (lexical-address-set! address val env)
  (set-car! (lexical-address-cell address env) val)
  'ok)

; --- テスト ---
(define (check name actual expected)
  (if (equal? actual expected)
      (begin (display name) (display ": OK (") (write actual) (display ")") (newline))
      (error "Unexpected result" name actual expected)))

(define (check-error name thunk)
  (let ((raised
         (with-handlers ((exn:fail? (lambda (e) (exn-message e))))
           (thunk)
           false)))
    (if raised
        (begin (display name) (display ": OK (error: ") (display raised) (display ")") (newline))
        (error "Expected error, but succeeded" name))))

; 本文 5.5.6 の例に対応する環境を構築
; フレーム 0: (y z)       -> (60 30)
; フレーム 1: (a b c d e) -> (1 2 3 4 5)
; フレーム 2: (x y)       -> (3 4)
(define test-env
  (extend-environment
   '(y z) '(60 30)
   (extend-environment
    '(a b c d e) '(1 2 3 4 5)
    (extend-environment
     '(x y) '(3 4)
     the-empty-environment))))

(check 'lookup-y-inner (lexical-address-lookup '(0 0) test-env) 60)
(check 'lookup-z       (lexical-address-lookup '(0 1) test-env) 30)
(check 'lookup-c       (lexical-address-lookup '(1 2) test-env) 3)
(check 'lookup-x       (lexical-address-lookup '(2 0) test-env) 3)
(check 'lookup-y-outer (lexical-address-lookup '(2 1) test-env) 4)

; set! で値を書き換え、対応するフレームのみ変更されることを確認
(lexical-address-set! '(2 0) 99 test-env)
(check 'after-set-x       (lexical-address-lookup '(2 0) test-env) 99)
(check 'y-inner-unchanged (lexical-address-lookup '(0 0) test-env) 60)

(lexical-address-set! '(0 0) 600 test-env)
(check 'after-set-y-inner (lexical-address-lookup '(0 0) test-env) 600)
(check 'y-outer-unchanged (lexical-address-lookup '(2 1) test-env) 4)

; *unassigned* の参照でエラーになることを確認
(define unassigned-env
  (extend-environment
   '(u v) '(*unassigned* 42)
   the-empty-environment))

(check 'lookup-assigned (lexical-address-lookup '(0 1) unassigned-env) 42)
(check-error 'lookup-unassigned
             (lambda () (lexical-address-lookup '(0 0) unassigned-env)))

; set! で *unassigned* を初期化すれば参照できることを確認
(lexical-address-set! '(0 0) 100 unassigned-env)
(check 'lookup-after-init (lexical-address-lookup '(0 0) unassigned-env) 100)
