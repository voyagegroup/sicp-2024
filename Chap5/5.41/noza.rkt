#lang sicp

(#%provide find-variable)

(define (make-lexical-address frame displacement)
  (list frame displacement))

; 問題 5.41: find-variable
(define (find-variable var cenv)
  (define (env-loop frames frame-num)
    (define (scan vars displacement-num)
      (cond ((null? vars)
             (env-loop (cdr frames) (+ frame-num 1)))
            ((eq? var (car vars))
             (make-lexical-address frame-num displacement-num))
            (else
             (scan (cdr vars) (+ displacement-num 1)))))
    (if (null? frames)
        'not-found
        (scan (car frames) 0)))
  (env-loop cenv 0))

; --- テスト ---
(define (check name actual expected)
  (if (equal? actual expected)
      (begin (display name) (display ": OK (") (write actual) (display ")") (newline))
      (error "Unexpected result" name actual expected)))

; 問題文の例 (<e1> の翻訳時環境)
(define e1-cenv '((y z) (a b c d e) (x y)))

(check 'find-c         (find-variable 'c e1-cenv) '(1 2))
(check 'find-x         (find-variable 'x e1-cenv) '(2 0))
(check 'find-w         (find-variable 'w e1-cenv) 'not-found)
(check 'find-y-shadow  (find-variable 'y e1-cenv) '(0 0))
(check 'find-z         (find-variable 'z e1-cenv) '(0 1))

; 本文の例 (<e2> の翻訳時環境)
(define e2-cenv '((a b c d e) (x y)))

(check 'e2-find-c      (find-variable 'c e2-cenv) '(0 2))
(check 'e2-find-x      (find-variable 'x e2-cenv) '(1 0))
(check 'e2-find-y      (find-variable 'y e2-cenv) '(1 1))

; エッジケース: 空の翻訳時環境、空フレームを含む翻訳時環境
(check 'empty-cenv     (find-variable 'x '()) 'not-found)
(check 'skip-empty-1   (find-variable 'a '(() (a b) () (x))) '(1 0))
(check 'skip-empty-2   (find-variable 'x '(() (a b) () (x))) '(3 0))
(check 'skip-empty-nf  (find-variable 'z '(() (a b) () (x))) 'not-found)
