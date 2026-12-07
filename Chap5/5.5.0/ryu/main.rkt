#lang sicp

(#%require racket/include)

(include "compiler.rkt")
(include "syntax.rkt")

(define (show-code exp)
  (for-each
   (lambda (instruction)
     (display instruction)
     (newline))
   (statements (compile exp 'val 'next))))

(for-each
 (lambda (instruction)
   (display instruction)
   (newline))
 (statements
  (compile '(f a b c) 'val 'next)))