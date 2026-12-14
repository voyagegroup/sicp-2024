;; 環境はフレームのリスト
(define the-empty-environment '())

;; フレームは「変数名のリスト」と「値のリスト」のペア
(define (make-frame variables values)
  (cons variables values))

(define (frame-variables frame)
  (car frame))

(define (frame-values frame)
  (cdr frame))

(define (extend-environment vars vals base-env)
  (if (= (length vars) (length vals))
      (cons (make-frame vars vals) base-env)
      (error "Argument count mismatch -- EXTEND-ENVIRONMENT"
             vars vals)))

;; 5.39
;; (0 0):現在のフレームの最初の変数
;; (0 1):現在のフレームの2番目の変数
;; (1 0):一つ外側のフレームの最初の変数

;; 文面アドレスは (フレーム番号 変位)。両方0から数える。
(define (make-lexical-address frame-number displacement)
  (list frame-number displacement))

(define (lexical-address-frame-number address)
  (car address))

(define (lexical-address-displacement address)
  (cadr address))

;; 指定位置の値を格納したペアを取得
(define (lexical-address-value-cell address env)
  (let ((frame
         (list-ref
          env
          (lexical-address-frame-number address))))
    (list-tail
     (frame-values frame)
     (lexical-address-displacement address))))

(define (lexical-address-lookup address env)
  (let ((value
         (car (lexical-address-value-cell address env))))
    (if (eq? value '*unassigned*)
        (error "Unassigned variable -- LEXICAL-ADDRESS-LOOKUP"
               address)
        value)))

(define (lexical-address-set! address value env)
  (set-car!
   (lexical-address-value-cell address env)
   value))

