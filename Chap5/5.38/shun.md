## a

```
(define (spread-arguments operands)
  (let ((code1 (compile (car operands) 'arg1 'next))
        (code2 (compile (cadr operands) 'arg2 'next)))
    (preserving '(env) code1
                (preserving '(arg1) code2
                            (make-instruction-sequence '(arg1) '() '())))))

(define all-regs '(env proc val argl arg1 arg2 continue))
```

## b

```
(define (compile-open-code exp target linkage)
  (let ((operator (car exp)))
    (end-with-linkage
     linkage
     (append-instruction-sequences
      (spread-arguments (cdr exp))
      (make-instruction-sequence
       '(arg1 arg2) (list target) `((assign ,target
                                       (op ,operator)
                                       (reg arg1)
                                       (reg arg2))))))))

(define (open-code? exp)
  (or
   (tagged-list? exp '=)
   (tagged-list? exp '+)
   (tagged-list? exp '-)
   (tagged-list? exp '*)
   (tagged-list? exp '/)))
```

## c

オープンコードの実行に分岐が不要になった分、命令が少なくなっている。
また、オープンコードの実行にレジスタの退避が不要になりスタックの使用が減った。

### オープンコードあり

```
(assign val (op make-compiled-procedure) (label entry1) (reg env))
(goto (label after-lambda2))
entry1
(assign env (op compiled-procedure-env) (reg proc))
(assign env (op extend-environment) (const (n)) (reg argl) (reg env))
(assign arg1 (op lookup-variable-value) (const n) (reg env))
(assign arg2 (const 1))
(assign val (op =) (reg arg1) (reg arg2))
(test (op false?) (reg val))
(branch (label false-branch4))
true-branch3
(assign val (const 1))
(goto (reg continue))
false-branch4
(save continue)
(save env)
(assign proc (op lookup-variable-value) (const factorial) (reg env))
(assign arg1 (op lookup-variable-value) (const n) (reg env))
(assign arg2 (const 1))
(assign val (op -) (reg arg1) (reg arg2))
(assign argl (op list) (reg val))
(test (op primitive-procedure?) (reg proc))
(branch (label primitive-branch6))
compiled-branch7
(assign continue (label proc-return9))
(assign val (op compiled-procedure-entry) (reg proc))
(goto (reg val))
proc-return9
(assign arg1 (reg val))
(goto (label after-call8))
primitive-branch6
(assign arg1 (op apply-primitive-procedure) (reg proc) (reg argl))
after-call8
(restore env)
(assign arg2 (op lookup-variable-value) (const n) (reg env))
(assign val (op *) (reg arg1) (reg arg2))
(restore continue)
(goto (reg continue))
after-if5
after-lambda2
(perform (op define-variable!) (const factorial) (reg val) (reg env))
(assign val (const ok))
(goto (reg continue))
done
> (compile-and-eval
 '(define (factorial n)
    (if (= n 1) 1 (* (factorial (- n 1)) n))))
(compile-and-eval '(factorial 5))   ; 120 になるか
(print-stack-statistics)
ok
120
(total-pushes 8 maximum-depth 8 current-depth 0)
```

```
(assign val (op make-compiled-procedure) (label entry1) (reg env))
(goto (label after-lambda2))
entry1
(assign env (op compiled-procedure-env) (reg proc))
(assign env (op extend-environment) (const (n)) (reg argl) (reg env))
(save continue)
(save env)
(assign proc (op lookup-variable-value) (const =) (reg env))
(assign val (const 1))
(assign argl (op list) (reg val))
(assign val (op lookup-variable-value) (const n) (reg env))
(assign argl (op cons) (reg val) (reg argl))
(test (op primitive-procedure?) (reg proc))
(branch (label primitive-branch6))
compiled-branch7
(assign continue (label after-call8))
(assign val (op compiled-procedure-entry) (reg proc))
(goto (reg val))
primitive-branch6
(assign val (op apply-primitive-procedure) (reg proc) (reg argl))
after-call8
(restore env)
(restore continue)
(test (op false?) (reg val))
(branch (label false-branch4))
true-branch3
(assign val (const 1))
(goto (reg continue))
false-branch4
(assign proc (op lookup-variable-value) (const *) (reg env))
(save continue)
(save proc)
(assign val (op lookup-variable-value) (const n) (reg env))
(assign argl (op list) (reg val))
(save argl)
(assign proc (op lookup-variable-value) (const factorial) (reg env))
(save proc)
(assign proc (op lookup-variable-value) (const -) (reg env))
(assign val (const 1))
(assign argl (op list) (reg val))
(assign val (op lookup-variable-value) (const n) (reg env))
(assign argl (op cons) (reg val) (reg argl))
(test (op primitive-procedure?) (reg proc))
(branch (label primitive-branch9))
compiled-branch10
(assign continue (label after-call11))
(assign val (op compiled-procedure-entry) (reg proc))
(goto (reg val))
primitive-branch9
(assign val (op apply-primitive-procedure) (reg proc) (reg argl))
after-call11
(assign argl (op list) (reg val))
(restore proc)
(test (op primitive-procedure?) (reg proc))
(branch (label primitive-branch12))
compiled-branch13
(assign continue (label after-call14))
(assign val (op compiled-procedure-entry) (reg proc))
(goto (reg val))
primitive-branch12
(assign val (op apply-primitive-procedure) (reg proc) (reg argl))
after-call14
(restore argl)
(assign argl (op cons) (reg val) (reg argl))
(restore proc)
(restore continue)
(test (op primitive-procedure?) (reg proc))
(branch (label primitive-branch15))
compiled-branch16
(assign val (op compiled-procedure-entry) (reg proc))
(goto (reg val))
primitive-branch15
(assign val (op apply-primitive-procedure) (reg proc) (reg argl))
(goto (reg continue))
after-call17
after-if5
after-lambda2
(perform (op define-variable!) (const factorial) (reg val) (reg env))
(assign val (const ok))
(goto (reg continue))
done
> (compile-and-eval
 '(define (factorial n)
    (if (= n 1) 1 (* (factorial (- n 1)) n))))
(compile-and-eval '(factorial 5))   ; 120 になるか
(print-stack-statistics)
ok
120
(total-pushes 26 maximum-depth 14 current-depth 0)
```

## d

```
(define (->binary-combination exp)
  (expand-operands (car exp) (cadr exp) (cddr exp)))

(define (expand-operands operator acc rest)
  (if
   (null? rest)
   acc
   (expand-operands operator (list operator acc (car rest)) (cdr rest))))

(->binary-combination '(+ a b c d))
```

```
> (display-compiled-code '(+ 1 2 3 4))
(assign arg1 (const 1))
(assign arg2 (const 2))
(assign arg1 (op +) (reg arg1) (reg arg2))
(assign arg2 (const 3))
(assign arg1 (op +) (reg arg1) (reg arg2))
(assign arg2 (const 4))
(assign val (op +) (reg arg1) (reg arg2))
(goto (reg continue))
done
> (compile-and-eval '(+ 1 2 3 4))   ; 10
(compile-and-eval '(* 1 2 3 4))   ; 24
10
24
```