#lang sicp

(#%require (file "../0.0/noza-translator.rkt"))

(define factorial-code
  (compile
   '(define (factorial n)
      (define (iter product counter)
        (if (> counter n)
            product
            (iter (* counter product)
                  (+ counter 1))))
      (iter 1 1))
   'val
   'next))

(for-each (lambda (inst) (write inst) (newline))
          (statements factorial-code))
