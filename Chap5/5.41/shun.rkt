#lang sicp

(define (find-variable var ctenv)
  (define (find-var frame finded-list)
    (- (length frame) (length finded-list)))
  (define (frame-itr ctenv count)
    (if (null? ctenv)
        'not-found
        (let* ((frame (car ctenv))
               (finded-list (memq var frame)))
          (if finded-list
              (list count (find-var frame finded-list))
              (frame-itr (cdr ctenv) (+ count 1))))))
  (frame-itr ctenv 0))

(find-variable 'c '((y z) (a b c d e) (x y)))

(find-variable 'x '((y z) (a b c d e) (x y)))

(find-variable 'w '((y z) (a b c d e) (x y)))