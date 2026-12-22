(define (compile exp target linkage compile-env)
  (cond ((self-evaluating? exp)
         (compile-self-evaluating exp target linkage compile-env))
        ((quoted? exp) (compile-quoted exp target linkage compile-env))
        ((variable? exp)
         (compile-variable exp target linkage compile-env))
        ((assignment? exp)
         (compile-assignment exp target linkage compile-env))
        ((definition? exp)
         (compile-definition exp target linkage compile-env))
        ((if? exp) (compile-if exp target linkage compile-env))
        ((lambda? exp) (compile-lambda exp target linkage compile-env))
        ((begin? exp)
         (compile-sequence (begin-actions exp)
                           target
                           linkage
                           compile-env))
        ((cond? exp) (compile (cond->if exp) target linkage compile-env))
        ((open-code? exp compile-env)
         (compile-open-coded exp target linkage compile-env))
        ((application? exp)
         (compile-application exp target linkage compile-env))
        (else
         (error "Unknown expression type -- COMPILE" exp))))

(define (make-instruction-sequence needs modifies statements)
  (list needs modifies statements))

(define (empty-instruction-sequence)
  (make-instruction-sequence '() '() '()))

; 接続コードの翻訳

(define (compile-linkage linkage)
  (cond ((eq? linkage 'return)
         (make-instruction-sequence '(continue) '()
                                    '((goto (reg continue)))))
        ((eq? linkage 'next)
         (empty-instruction-sequence))
        (else
         (make-instruction-sequence '() '()
                                    `((goto (label , linkage)))))))


(define (end-with-linkage linkage instruction-sequence)
  (preserving '(continue)
              instruction-sequence
              (compile-linkage linkage)))

; 単純式の翻訳
(define (compile-self-evaluating exp target linkage compile-env)
  (end-with-linkage linkage
                    (make-instruction-sequence '() (list target)
                                               `((assign , target (const ,exp))))))

(define (compile-quoted exp target linkage compile-env)
  (end-with-linkage linkage
                    (make-instruction-sequence '() (list target)
                                               `((assign , target (const , (text-of-quotation exp)))))))

#| 5.42
(define (compile-variable exp target linkage compile-env)
  (end-with-linkage linkage
                    (make-instruction-sequence '(env) (list target)
                                               `((assign , target
                                                         (op lookup-variable-value)
                                                         (const ,exp)
                                                         (reg env))))))



(define (compile-assignment exp target linkage compile-env)
  (let ((var (assignment-variable exp))
        (get-value-code
         (compile (assignment-value exp) 'val 'next compile-env)))
    (end-with-linkage linkage
                      (preserving '(env)
                                  get-value-code
                                  (make-instruction-sequence '(env val) (list target)
                                                             `((perform (op set-variable-value!)
                                                                        (const , var)
                                                                        (reg val)
                                                                        (reg env))
                                                               (assign ,target (const ok))))))))

|#

(define (compile-definition  exp target linkage compile-env)
  (let ((var (definition-variable exp))
        (get-value-code
         (compile (definition-value exp) 'val 'next compile-env)))
    (end-with-linkage linkage
                      (preserving '(env)
                                  get-value-code
                                  (make-instruction-sequence '(env val) (list target)
                                                             `((perform (op define-variable!)
                                                                        (const ,var)
                                                                        (reg val)
                                                                        (reg env))
                                                               (assign ,target (const ok))))))))

; 条件式の翻訳
(define (compile-if exp target linkage compile-env)
  (let ((t-branch (make-label 'true-branch))
        (f-branch (make-label 'false-branch))
        (after-if (make-label 'after-if)))
    (let ((consequent-linkage
           (if (eq? linkage 'next) after-if linkage)))
      (let ((p-code (compile (if-predicate exp) 'val 'next compile-env))
            (c-code
             (compile
              (if-consequent exp) target consequent-linkage compile-env))
            (a-code
             (compile (if-alternative exp) target linkage compile-env)))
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

; 並びの翻訳
; 5.40 再帰呼び出しにも渡す
(define (compile-sequence seq target linkage compile-env)
  (if (last-exp? seq)
      (compile (first-exp seq) target linkage compile-env)
      (preserving
       '(env continue)
       (compile (first-exp seq) target 'next compile-env)
       (compile-sequence
        (rest-exps seq) target linkage compile-env))))

; lambda式の翻訳
(define (compile-lambda exp target linkage compile-env)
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
        (compile-lambda-body exp proc-entry compile-env))
       after-lambda))))

; 5.40 仮引数のリストをせん頭に追加して本体を翻訳
(define (compile-lambda-body exp proc-entry compile-env)
  (let ((formals (lambda-parameters exp)))

    ; 5.40 デバッグ
    (display "body compile-env: ")
    (display (cons formals compile-env))
    (newline)
    
    (append-instruction-sequences
     (make-instruction-sequence
      '(env proc argl)
      '(env)
      `(,proc-entry
        (assign env
                (op compiled-procedure-env)
                (reg proc))
        (assign env
                (op extend-environment)
                (const ,formals)
                (reg argl)
                (reg env))))
     (compile-sequence
      (scan-out-defines (lambda-body exp))
      'val
      'return
      (cons formals compile-env)))))

; 5.5.3 組み合わせの翻訳
(define (compile-application exp target linkage compile-env)
  (let ((proc-code (compile (operator exp) 'proc 'next compile-env))
        (operand-codes
         (map (lambda (operand) (compile operand 'val 'next compile-env))
              (operands exp))))
    (preserving '(env continue)
                proc-code
                (preserving '(proc continue)
                            (construct-arglist operand-codes)
                            (compile-procedure-call target linkage)))))

(define (construct-arglist operand-codes)
  (if (null? operand-codes)
      (make-instruction-sequence
       '()
       '(argl)
       '((assign argl (const ()))))
      (append-instruction-sequences
       (let ((code-to-get-first-arg
              (append-instruction-sequences
               (car operand-codes)
               (make-instruction-sequence
                '(val)
                '(argl)
                '((assign argl (op list) (reg val)))))))
         (if (null? (cdr operand-codes))
             code-to-get-first-arg
             (preserving
              '(env)
              code-to-get-first-arg
              (code-to-get-rest-args
               (cdr operand-codes)))))
       ;; cons で逆順に蓄積した引数を、元の順序に戻す
       (make-instruction-sequence
        '(argl)
        '(argl)
        '((assign argl (op reverse) (reg argl)))))))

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

; 手続きの作用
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


; 翻訳した手続きの作用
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



; 5.5.4 命令列の組合せ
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
        (preserving (cdr regs)
                    (make-instruction-sequence
                     (list-union (list first-reg)
                                 (registers-needed seq1))
                     (list-difference (registers-modified seq1)
                                      (list first-reg))
                     (append `((save ,first-reg))
                             (statements seq1)
                             `((restore ,first-reg))))
                    seq2))))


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

; 5.38 a
; spread-argumentsは被演算子のリストをとり, 連続した引数レジスタを標的として被演算子を翻訳する
(define (spread-arguments operands compile-env)
  (let ((arg1-code
         (compile (car operands) 'arg1 'next compile-env))
        (arg2-code
         (compile (cadr operands) 'arg2 'next compile-env)))
    (preserving
     '(env)
     arg1-code
     (preserving
      '(arg1)
      arg2-code
      (make-instruction-sequence
       '(arg1 arg2)
       '()
       '())))))

(define (compile-open-coded exp target linkage compile-env)
  (let ((args (operands exp)))
    (if (not (= (length args) 2))
        (error "Expected two operands -- COMPILE-OPEN-CODED"
               exp)
        (end-with-linkage
         linkage
         (append-instruction-sequences
          (spread-arguments args compile-env)
          (make-instruction-sequence
           '(arg1 arg2)
           (list target)
           `((assign ,target
                     (op ,(operator exp))
                     (reg arg1)
                     (reg arg2)))))))))

; 5.41
(define (find-variable var compile-env)
  (define (scan-frames frames frame-number)
    (define (scan-vars vars displacement)
      (cond ((null? vars)
             (scan-frames (cdr frames)
                          (+ frame-number 1)))
            ((eq? var (car vars))
             (list frame-number displacement))
            (else
             (scan-vars (cdr vars)
                        (+ displacement 1)))))
    (if (null? frames)
        'not-found
        (scan-vars (car frames) 0)))
  (scan-frames compile-env 0))

; 5.42
(define (compile-variable exp target linkage compile-env)
  (let ((address (find-variable exp compile-env)))
    (end-with-linkage
     linkage
     (make-instruction-sequence
      '(env)
      (list target)
      (if (eq? address 'not-found)
          `((assign ,target
                    (op lookup-variable-value)
                    (const ,exp)
                    (reg env)))
          `((assign ,target
                    (op lexical-address-lookup)
                    (const ,address)
                    (reg env)))))))) 

(define (compile-assignment exp target linkage compile-env)
  (let* ((var (assignment-variable exp))
         (address (find-variable var compile-env))
         (get-value-code
          (compile (assignment-value exp)
                   'val
                   'next
                   compile-env)))
    (end-with-linkage
     linkage
     (preserving
      '(env)
      get-value-code
      (make-instruction-sequence
       '(env val)
       (list target)
       (append
        (if (eq? address 'not-found)
            `((perform (op set-variable-value!)
                       (const ,var)
                       (reg val)
                       (reg env)))
            `((perform (op lexical-address-set!)
                       (const ,address)
                       (reg val)
                       (reg env))))
        `((assign ,target (const ok)))))))))


; 5.43
(define (scan-out-defines body)
  (define (transform definitions expressions)
    (if (null? definitions)
        expressions
        (let ((variables
               (map definition-variable definitions))
              (assignments
               (map
                (lambda (definition)
                  (list 'set!
                        (definition-variable definition)
                        (definition-value definition)))
                definitions)))
          ;; 手続き本体なので、変換した式をリストに包んで返す
          (list
           (cons
            (make-lambda
             variables
             (append assignments expressions))
            (map
             (lambda (variable)
               (list 'quote '*unassigned*))
             variables))))))

  (define (scan remaining definitions expressions)
    (cond ((null? remaining)
           (transform (reverse definitions)
                      (reverse expressions)))
          ((definition? (car remaining))
           (scan (cdr remaining)
                 (cons (car remaining) definitions)
                 expressions))
          (else
           (scan (cdr remaining)
                 definitions
                 (cons (car remaining) expressions)))))

  (scan body '() '()))







                                    



