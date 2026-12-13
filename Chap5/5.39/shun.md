```scheme
(define (lexical-address-lookup lexical-address atenv)
  (let* ((frame (list-ref atenv (car lexical-address)))
         (var (list-ref (frame-values frame) (cadr lexical-address))))
    (if (eq? var '*unassigned*)
        (error "unassigned variable")
        var)))

(define (lexical-address-set! lexical-address atenv val)
  (define (setval-itr li count)
    (if (= count 0)
        (set-car! li val)
        (setval-itr (cdr li) (- count 1))))
  (let ((frame (list-ref atenv (car lexical-address))))
    (setval-itr (frame-values frame) (cadr lexical-address))))


(define e (list (cons '(y z) '(6 10)) (cons '(x y) '(3 4))))
(lexical-address-set! '(1 0) e 100)
(lexical-address-lookup '(1 0) e)  ; => 100
```