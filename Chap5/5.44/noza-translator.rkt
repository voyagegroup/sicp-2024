#lang sicp

(#%require (file "../0.0/noza-evaluator-support.rkt")
           (file "../0.0/noza.rkt"))

(#%provide compile
           empty-compile-time-env
           extend-compile-time-env
           find-variable
           scan-out-defines
           statements
           registers-needed
           registers-modified)

(define label-counter 0)

(define (new-label-number)
  (set! label-counter (+ 1 label-counter))
  label-counter)

(define (make-label name)
  (string->symbol
   (string-append (symbol->string name)
                  (number->string (new-label-number)))))

; 翻訳時環境 (compile-time environment)
(define empty-compile-time-env '())

(define (extend-compile-time-env formals cenv)
  (cons formals cenv))

(define (make-lexical-address frame displacement)
  (list frame displacement))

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

(define (compile exp target linkage cenv)
  (cond ((self-evaluating? exp)
         (compile-self-evaluating exp target linkage cenv))
        ((quoted? exp)
         (compile-quoted exp target linkage cenv))
        ((variable? exp)
         (compile-variable exp target linkage cenv))
        ((assignment? exp)
         (compile-assignment exp target linkage cenv))
        ((definition? exp)
         (compile-definition exp target linkage cenv))
        ((if? exp)
         (compile-if exp target linkage cenv))
        ((lambda? exp)
         (compile-lambda exp target linkage cenv))
        ((begin? exp)
         (compile-sequence (begin-actions exp)
                           target
                           linkage
                           cenv))
        ((cond? exp)
         (compile (cond->if exp) target linkage cenv))
        ((let? exp)
         (compile (let->combination exp) target linkage cenv))
        ((open-code? exp cenv)
         (compile-open-code exp target linkage cenv))
        ((application? exp)
         (compile-application exp target linkage cenv))
        (else
         (error "Unknown expression type -- COMPILE" exp))))

(define (make-instruction-sequence needs modifies statements)
  (list needs modifies statements))

(define (empty-instruction-sequence)
  (make-instruction-sequence '() '() '()))

(define (compile-linkage linkage)
  (cond ((eq? linkage 'return)
         (make-instruction-sequence '(continue) '()
                                    '((goto (reg continue)))))
        ((eq? linkage 'next)
         (empty-instruction-sequence))
        (else
         (make-instruction-sequence '() '()
                                    `((goto (label ,linkage)))))))

(define (end-with-linkage linkage instruction-sequence)
  (preserving '(continue)
              instruction-sequence
              (compile-linkage linkage)))

(define (compile-self-evaluating exp target linkage cenv)
  (end-with-linkage linkage
                    (make-instruction-sequence '() (list target)
                                               `((assign ,target (const ,exp))))))

(define (compile-quoted exp target linkage cenv)
  (end-with-linkage linkage
                    (make-instruction-sequence '() (list target)
                                               `((assign ,target (const ,(text-of-quotation exp)))))))

(define (compile-variable exp target linkage cenv)
  (let ((addr (find-variable exp cenv)))
    (end-with-linkage
     linkage
     (if (eq? addr 'not-found)
         (make-instruction-sequence
          '()
          (list target)
          `((assign ,target (op get-global-environment))
            (assign ,target
                    (op lookup-variable-value)
                    (const ,exp)
                    (reg ,target))))
         (make-instruction-sequence
          '(env)
          (list target)
          `((assign ,target
                    (op lexical-address-lookup)
                    (const ,addr)
                    (reg env))))))))

(define (compile-assignment exp target linkage cenv)
  (let ((var (assignment-variable exp))
        (get-value-code
         (compile (assignment-value exp) 'val 'next cenv)))
    (let ((addr (find-variable var cenv)))
      (end-with-linkage
       linkage
       (if (eq? addr 'not-found)
           (append-instruction-sequences
            get-value-code
            (make-instruction-sequence
             '(val)
             (list 'env target)
             `((assign env (op get-global-environment))
               (perform (op set-variable-value!)
                        (const ,var)
                        (reg val)
                        (reg env))
               (assign ,target (const ok)))))
           (preserving '(env)
                       get-value-code
                       (make-instruction-sequence
                        '(env val)
                        (list target)
                        `((perform (op lexical-address-set!)
                                   (const ,addr)
                                   (reg val)
                                   (reg env))
                          (assign ,target (const ok))))))))))

(define (compile-definition exp target linkage cenv)
  (let ((var (definition-variable exp))
        (get-value-code
         (compile (definition-value exp) 'val 'next cenv)))
    (end-with-linkage linkage
                      (preserving '(env)
                                  get-value-code
                                  (make-instruction-sequence '(env val) (list target)
                                                             `((perform (op define-variable!)
                                                                        (const ,var)
                                                                        (reg val)
                                                                        (reg env))
                                                               (assign ,target (const ok))))))))

(define (compile-if exp target linkage cenv)
  (let ((t-branch (make-label 'true-branch))
        (f-branch (make-label 'false-branch))
        (after-if (make-label 'after-if)))
    (let ((consequent-linkage
           (if (eq? linkage 'next) after-if linkage)))
      (let ((p-code (compile (if-predicate exp) 'val 'next cenv))
            (c-code
             (compile
              (if-consequent exp) target consequent-linkage cenv))
            (a-code
             (compile (if-alternative exp) target linkage cenv)))
        (preserving '(env continue)
                    p-code
                    (append-instruction-sequences
                     (make-instruction-sequence '(val) '()
                                                `((test (op false?) (reg val))
                                                  (branch (label ,f-branch))))
                     (parallel-instruction-sequences
                      (append-instruction-sequences t-branch c-code)
                      (append-instruction-sequences f-branch a-code))
                     after-if))))))

(define (compile-sequence seq target linkage cenv)
  (if (last-exp? seq)
      (compile (first-exp seq) target linkage cenv)
      (preserving '(env continue)
                  (compile (first-exp seq) target 'next cenv)
                  (compile-sequence (rest-exps seq) target linkage cenv))))

(define (compile-lambda exp target linkage cenv)
  (let ((proc-entry (make-label 'entry))
        (after-lambda (make-label 'after-lambda)))
    (let ((lambda-linkage
           (if (eq? linkage 'next) after-lambda linkage)))
      (append-instruction-sequences
       (tack-on-instruction-sequence
        (end-with-linkage lambda-linkage
                          (make-instruction-sequence '(env) (list target)
                                                     `((assign ,target
                                                               (op make-compiled-procedure)
                                                               (label ,proc-entry)
                                                               (reg env)))))
        (compile-lambda-body exp proc-entry cenv))
       after-lambda))))

(define (make-lambda parameters body)
  (cons 'lambda (cons parameters body)))

(define (let? exp) (tagged-list? exp 'let))
(define (let-bindings exp) (cadr exp))
(define (let-body exp) (cddr exp))
(define (let->combination exp)
  (let ((vars (map car (let-bindings exp)))
        (vals (map cadr (let-bindings exp))))
    (cons (make-lambda vars (let-body exp)) vals)))

(define (scan-out-defines body)
  (define (split exps defs rest)
    (cond ((null? exps)
           (cons (reverse defs) (reverse rest)))
          ((definition? (car exps))
           (split (cdr exps) (cons (car exps) defs) rest))
          (else
           (split (cdr exps) defs (cons (car exps) rest)))))
  (let* ((splitted (split body '() '()))
         (defs (car splitted))
         (rest (cdr splitted)))
    (if (null? defs)
        body
        (let ((bindings
               (map (lambda (def)
                      (list (definition-variable def) ''*unassigned*))
                    defs))
              (sets
               (map (lambda (def)
                      (list 'set! (definition-variable def) (definition-value def)))
                    defs)))
          (list (cons 'let (cons bindings (append sets rest))))))))

(define (compile-lambda-body exp proc-entry cenv)
  (let ((formals (lambda-parameters exp)))
    (append-instruction-sequences
     (make-instruction-sequence '(env proc argl) '(env)
                                `(,proc-entry
                                  (assign env (op compiled-procedure-env) (reg proc))
                                  (assign env
                                          (op extend-environment)
                                          (const ,formals)
                                          (reg argl)
                                          (reg env))))
     (compile-sequence (scan-out-defines (lambda-body exp))
                       'val
                       'return
                       (extend-compile-time-env formals cenv)))))

(define (make-compiled-procedure entry env)
  (list 'compiled-procedure entry env))

(define (compiled-procedure? proc)
  (tagged-list? proc 'compiled-procedure))

(define (compiled-procedure-entry c-proc) (cadr c-proc))

(define (compiled-procedure-env c-proc) (caddr c-proc))

(define (compile-application exp target linkage cenv)
  (let ((proc-code (compile (operator exp) 'proc 'next cenv))
        (operand-codes
         (map (lambda (operand) (compile operand 'val 'next cenv))
              (operands exp))))
    (preserving '(env continue)
                proc-code
                (preserving '(proc continue)
                            (construct-arglist operand-codes)
                            (compile-procedure-call target linkage)))))

(define (construct-arglist operand-codes)
  (let ((operand-codes (reverse operand-codes)))
    (if (null? operand-codes)
        (make-instruction-sequence '() '(argl)
                                   '((assign argl (const ()))))
        (let ((code-to-get-last-arg
               (append-instruction-sequences
                (car operand-codes)
                (make-instruction-sequence '(val) '(argl)
                                           '((assign argl (op list) (reg val)))))))
          (if (null? (cdr operand-codes))
              code-to-get-last-arg
              (preserving '(env)
                          code-to-get-last-arg
                          (code-to-get-rest-args
                           (cdr operand-codes))))))))

(define (code-to-get-rest-args operand-codes)
  (let ((code-for-next-arg
         (preserving '(argl)
                     (car operand-codes)
                     (make-instruction-sequence '(val argl) '(argl)
                                                '((assign argl
                                                          (op cons) (reg val) (reg argl)))))))
    (if (null? (cdr operand-codes))
        code-for-next-arg
        (preserving '(env)
                    code-for-next-arg
                    (code-to-get-rest-args (cdr operand-codes))))))

(define (compile-procedure-call target linkage)
  (let ((primitive-branch (make-label 'primitive-branch))
        (compiled-branch (make-label 'compiled-branch))
        (after-call (make-label 'after-call)))
    (let ((compiled-linkage
           (if (eq? linkage 'next) after-call linkage)))
      (append-instruction-sequences
       (make-instruction-sequence '(proc) '()
                                  `((test (op primitive-procedure?) (reg proc))
                                    (branch (label ,primitive-branch))))
       (parallel-instruction-sequences
        (append-instruction-sequences
         compiled-branch
         (compile-proc-appl target compiled-linkage))
        (append-instruction-sequences
         primitive-branch
         (end-with-linkage linkage
                           (make-instruction-sequence '(proc argl)
                                                      (list target)
                                                      `((assign ,target
                                                                (op apply-primitive-procedure)
                                                                (reg proc)
                                                                (reg argl)))))))
       after-call))))

(define (compile-proc-appl target linkage)
  (cond ((and (eq? target 'val) (not (eq? linkage 'return)))
         (make-instruction-sequence '(proc) all-regs
                                    `((assign continue (label ,linkage))
                                      (assign val (op compiled-procedure-entry)
                                              (reg proc))
                                      (goto (reg val)))))
        ((and (not (eq? target 'val))
              (not (eq? linkage 'return)))
         (let ((proc-return (make-label 'proc-return)))
           (make-instruction-sequence '(proc) all-regs
                                      `((assign continue (label ,proc-return))
                                        (assign val (op compiled-procedure-entry)
                                                (reg proc))
                                        (goto (reg val))
                                        ,proc-return
                                        (assign ,target (reg val))
                                        (goto (label ,linkage))))))
        ((and (eq? target 'val) (eq? linkage 'return))
         (make-instruction-sequence '(proc continue) all-regs
                                    '((assign val (op compiled-procedure-entry)
                                              (reg proc))
                                      (goto (reg val)))))
        ((and (not (eq? target 'val)) (eq? linkage 'return))
         (error "return linkage, target not val -- COMPILE"
                target))))

(define (open-code? exp cenv)
  (and (pair? exp)
       (memq (operator exp) '(= * - +))
       (eq? (find-variable (operator exp) cenv) 'not-found)))

(define (spread-arguments operand-list cenv)
  (let ((arg1-code (compile (car operand-list) 'arg1 'next cenv))
        (arg2-code (compile (cadr operand-list) 'arg2 'next cenv)))
    (list arg1-code arg2-code)))

(define (compile-open-code-binary op operand-list target linkage cenv)
  (let ((arg-codes (spread-arguments operand-list cenv)))
    (end-with-linkage
     linkage
     (preserving '(env)
                 (car arg-codes)
                 (preserving '(arg1)
                             (cadr arg-codes)
                             (make-instruction-sequence
                              '(arg1 arg2)
                              (list target)
                              `((assign ,target (op ,op) (reg arg1) (reg arg2)))))))))

(define (compile-open-code-multi op operand-list identity target linkage cenv)
  (cond ((null? operand-list)
         (compile identity target linkage cenv))
        ((null? (cdr operand-list))
         (compile (car operand-list) target linkage cenv))
        (else
         (let* ((arg-codes (spread-arguments operand-list cenv))
                (rest (cddr operand-list))
                (first-dest (if (null? rest) target 'arg1))
                (init-code
                 (preserving '(env)
                             (car arg-codes)
                             (preserving '(arg1)
                                         (cadr arg-codes)
                                         (make-instruction-sequence
                                          '(arg1 arg2)
                                          (list first-dest)
                                          `((assign ,first-dest (op ,op) (reg arg1) (reg arg2))))))))
           (define (extend-code acc-code remaining)
             (if (null? remaining)
                 acc-code
                 (let* ((dest (if (null? (cdr remaining)) target 'arg1))
                        (next-arg-code (compile (car remaining) 'arg2 'next cenv))
                        (step-code
                         (preserving '(arg1)
                                     next-arg-code
                                     (make-instruction-sequence
                                      '(arg1 arg2)
                                      (list dest)
                                      `((assign ,dest (op ,op) (reg arg1) (reg arg2)))))))
                   (extend-code (preserving '(env) acc-code step-code)
                                (cdr remaining)))))
           (end-with-linkage linkage (extend-code init-code rest))))))

(define (compile-open-code exp target linkage cenv)
  (let ((op (operator exp))
        (args (operands exp)))
    (cond ((eq? op '+) (compile-open-code-multi '+ args 0 target linkage cenv))
          ((eq? op '*) (compile-open-code-multi '* args 1 target linkage cenv))
          (else (compile-open-code-binary op args target linkage cenv)))))

(define all-regs '(env proc val argl continue arg1 arg2))

(define (registers-needed s)
  (if (symbol? s) '() (car s)))

(define (registers-modified s)
  (if (symbol? s) '() (cadr s)))

(define (statements s)
  (if (symbol? s) (list s) (caddr s)))

(define (needs-register? seq reg)
  (memq reg (registers-needed seq)))

(define (modifies-register? seq reg)
  (memq reg (registers-modified seq)))

(define (append-instruction-sequences . seqs)
  (define (append-2-sequences seq1 seq2)
    (make-instruction-sequence
     (list-union (registers-needed seq1)
                 (list-difference (registers-needed seq2)
                                  (registers-modified seq1)))
     (list-union (registers-modified seq1)
                 (registers-modified seq2))
     (append (statements seq1) (statements seq2))))
  (define (append-seq-list seqs)
    (if (null? seqs)
        (empty-instruction-sequence)
        (append-2-sequences (car seqs)
                            (append-seq-list (cdr seqs)))))
  (append-seq-list seqs))

(define (list-union s1 s2)
  (cond ((null? s1) s2)
        ((memq (car s1) s2) (list-union (cdr s1) s2))
        (else (cons (car s1) (list-union (cdr s1) s2)))))

(define (list-difference s1 s2)
  (cond ((null? s1) '())
        ((memq (car s1) s2) (list-difference (cdr s1) s2))
        (else (cons (car s1)
                    (list-difference (cdr s1) s2)))))

(define (preserving regs seq1 seq2)
  (if (null? regs)
      (append-instruction-sequences seq1 seq2)
      (let ((first-reg (car regs)))
        (if (and (needs-register? seq2 first-reg)
                 (modifies-register? seq1 first-reg))
            (preserving (cdr regs)
             (make-instruction-sequence
              (list-union (list first-reg)
                          (registers-needed seq1))
              (list-difference (registers-modified seq1)
                               (list first-reg))
              (append `((save ,first-reg))
                      (statements seq1)
                      `((restore ,first-reg))))
             seq2)
            (preserving (cdr regs) seq1 seq2)))))

(define (tack-on-instruction-sequence seq body-seq)
  (make-instruction-sequence
   (registers-needed seq)
   (registers-modified seq)
   (append (statements seq) (statements body-seq))))

(define (parallel-instruction-sequences seq1 seq2)
  (make-instruction-sequence
   (list-union (registers-needed seq1)
               (registers-needed seq2))
   (list-union (registers-modified seq1)
               (registers-modified seq2))
   (append (statements seq1) (statements seq2))))
