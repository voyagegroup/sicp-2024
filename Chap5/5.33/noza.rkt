#lang sicp

(#%require (file "../0.0/noza-translator.rkt"))

(define factorial-code
  (compile
   '(define (factorial n)
      (if (= n 1)
          1
          (* (factorial (- n 1)) n)))
   'val 'next))

(define factorial-alt-code
  (compile
   '(define (factorial-alt n)
      (if (= n 1)
          1
          (* n (factorial-alt (- n 1)))))
   'val 'next))

(define (count-instructions code op)
  (define (iter instructions count)
    (if (null? instructions)
        count
        (let ((inst (car instructions)))
          (iter (cdr instructions)
                (if (and (pair? inst)
                         (or (eq? op 'all) (eq? (car inst) op)))
                    (+ count 1)
                    count)))))
  (iter (statements code) 0))

(define (show-code name code)
  (display name)
  (newline)
  (for-each (lambda (inst) (write inst) (newline))
            (statements code))
  (display "instructions / save / restore: ")
  (write (list (count-instructions code 'all)
               (count-instructions code 'save)
               (count-instructions code 'restore)))
  (newline)
  (newline))

(show-code 'factorial factorial-code)
(show-code 'factorial-alt factorial-alt-code)
