#lang racket
(require racket/set racket/stream)
(require racket/fixnum)
; (require "interp-Lint.rkt")
; (require "interp-Lvar.rkt")
; (require "interp-Cvar.rkt")
; (require "type-check-Lvar.rkt")
; (require "type-check-Cvar.rkt")
(require "utilities.rkt")
(require "interp.rkt")
(provide (all-defined-out))

;----------------------------------------------------------------
;Assignment 3 addition
(require graph)
(require "multigraph.rkt")
(require "priority_queue.rkt")
(require "graph-printing.rkt")

;----------------------------------------------------------------
;Assignment 4 addition

; (require "interp-Lif.rkt")
; (require "interp-Cif.rkt")
; (require "type-check-Lif.rkt")
; (require "type-check-Cif.rkt")

;----------------------------------------------------------------
;Assignment 5 addition
; (require "interp-Lwhile.rkt")
; (require "interp-Cwhile.rkt")
; (require "type-check-Lwhile.rkt")
; (require "type-check-Cwhile.rkt")
(require data/queue)
;----------------------------------------------------------------
; Assignment 6 addition
(require "interp-Lvec.rkt")
(require "interp-Lvec-prime.rkt")
(require "interp-Lvecof-prime.rkt")
(require "interp-Cvec.rkt")
(require "type-check-Cvec.rkt")
(require "type-check-Lvec.rkt")
;----------------------------------------------------------------

;----------------------------------------------------------------

(define (shrink-expression expr)
  (match expr
    ;or e1 e2 -> if e1 then #t else e2
    [(Prim 'or (list e1 e2)) (If (shrink-expression e1) (Bool #t) (shrink-expression e2))] 
    ;and e1 e2 -> if e1 then e2 else #f
    [(Prim 'and (list e1 e2)) (If (shrink-expression e1) (shrink-expression e2) (Bool #f))]   
    [(Let var expr body) (Let var (shrink-expression expr) (shrink-expression body))]    
    [(Prim op exprs) (Prim op (for/list ([expr exprs]) (shrink-expression expr)))]    
    [(If condition then-branch else-branch)  
      (If (shrink-expression condition) 
          (shrink-expression then-branch) 
          (shrink-expression else-branch))]  
    [(SetBang var expr) (SetBang var (shrink-expression expr))]
    [(Begin es body) (Begin (map shrink-expression es) (shrink-expression body))]
    [(WhileLoop cnd expr) (WhileLoop (shrink-expression cnd) (shrink-expression expr))]
    [(HasType expr type) (HasType (shrink-expression expr) type)]  
    [_ expr]))

(define (shrink p)
  ; (displayln p)
  (match p
    [(Program info e) (Program info (shrink-expression e))]
    )
  )

;----------------------------------------------------------------

;; uniquify : Lvar -> Lvar

(define (uniquify-exp env)   
  (lambda (e)
    (match e
      [(HasType expr type) (HasType ((uniquify-exp env) expr) type)]
      [(Var x) (Var (dict-ref env x))]
      [(Int n) (Int n)]
      [(Bool b) (Bool b)]
      [(Let x e body)
        (let ([new-x (gensym x)])
          (let ([new-env (dict-set env x new-x)])
            (Let 
              new-x 
              ((uniquify-exp env) e) 
              ((uniquify-exp new-env) body)
            )))]
      [(If condition then-branch else-branch)
        (If 
          ((uniquify-exp env) condition) 
          ((uniquify-exp env) then-branch) 
          ((uniquify-exp env) else-branch)
        )]
      [(Prim op es)
       (Prim op (for/list ([esp es]) ((uniquify-exp env) esp)))]
      [(Begin es body)
       (Begin (map (uniquify-exp env) es) ((uniquify-exp env) body))]
      [(SetBang var expr)
       (SetBang (dict-ref env var) ((uniquify-exp env) expr))]
      [(WhileLoop cnd expr)
       (WhileLoop ((uniquify-exp env) cnd) ((uniquify-exp env) expr))])))

;; uniquify : Lvar -> Lvar
(define (uniquify p)
  ; (displayln p)
  (match p
    [(Program info e) (Program info ((uniquify-exp '()) e))]))

;----------------------------------------------------------------
; expose allocation pass:

(define (set-allocation-values vars index vector-name) ; vector-name is actually (Var vector-name)
  ; (displayln "Input to set-allocation-values")
  ; (display "vars: ")
  ; (displayln vars)
  ; (display "index: ")
  ; (displayln index)
  ; (display "vector-name ")
  ; (displayln vector-name)
  (match vars
    ['() '()]
    [(list var rest-list ...)
     (cons
        (Prim 'vector-set! (list vector-name (Int index) (Var var))) ; vector-name is actually (Var vector-name)
        (set-allocation-values rest-list (add1 index) vector-name)
     )
    ]
  ))


(define (add-lets exposed-args new-arg-vars output-rest-instr)
  (match new-arg-vars
    ['() output-rest-instr]
    [(list cur-var rest-var ...)
     (Let 
        cur-var 
        (car exposed-args)
        (add-lets 
          (cdr exposed-args) 
          rest-var 
          output-rest-instr
        )
      )]
  ))
(define (expose-allocation-vector expression)
  ; (display "Input to expose-allocation-vector")
  ; (displayln expression)
  (match expression
    [(HasType (Prim 'vector args) type)
     (let* ([exposed-args (map expose-allocation-exp args)]
            [new-arg-vars (for/list ([arg exposed-args]) (gensym 'vectorArg))]
            [new-vector-name (gensym 'vector)]
            [new-arg-length-bytes (* 8 (length exposed-args))]
            [arg-vars-vals (set-allocation-values new-arg-vars 0 (Var new-vector-name))])
            (define output 
              (Begin
                  ; Create and allocate space for the vector (# Check whether list needed here)
                 (list (
                          If 
                          ( 
                            Prim 
                            '<
                            (list
                              ( 
                                Prim 
                                '+ 
                                (list
                                  (GlobalValue 'free_ptr)
                                  (Int (+ 8 new-arg-length-bytes))
                                )
                              )
                              (GlobalValue 'fromspace_end)
                            )
                          )
                          (Void)
                          (Collect (+ 8 new-arg-length-bytes))
                        )
                  )
                  (Let new-vector-name (Allocate (length exposed-args) type)
                      (Begin
                        arg-vars-vals
                        (Var new-vector-name)
                      )
                  )
                )
            )
            (add-lets exposed-args new-arg-vars output)
     )
    ]
  )
)
(define (expose-allocation-exp expression)   
  (match expression
    [(HasType (Prim op args) type) (expose-allocation-vector expression)] ;(HasType (Prim 'vector args) type)
    [(HasType expr type) (HasType (expose-allocation-exp expr) type)]
    [(Var x) expression]
    [(Int n) expression]
    [(Bool b) expression]
    [(Void) expression]
    [(Let x e body)
     (Let x (expose-allocation-exp e) (expose-allocation-exp body))]
    [(If condition then-branch else-branch)
      (If 
        (expose-allocation-exp condition) 
        (expose-allocation-exp then-branch) 
        (expose-allocation-exp else-branch)
      )]
    [(Prim op es)
      (Prim op (for/list ([esp es]) (expose-allocation-exp esp)))]
    [(Begin es body)
      (Begin (map expose-allocation-exp es) (expose-allocation-exp body))]
    [(SetBang var expr)
      (SetBang var (expose-allocation-exp expr))]
    [(WhileLoop cnd expr)
      (WhileLoop (expose-allocation-exp cnd) (expose-allocation-exp expr))]
    [_ expression]))

(define (expose_allocation p)
  ; (display "Input to expose_allocation:")
  ; (displayln p)
  (match p
    [(Program info expr)
    ;  (displayln (expose-allocation-exp expr))
     (Program info (expose-allocation-exp expr))])
  ; (displayln p)
  ; p
  )

;----------------------------------------------------------------

;; remove-complex-opera* : Lvar -> Lvar^mon

;; (rco-atom exp1) -> returns a 2 values 
;;               ->(<atm exp> pair (<temp_var>,<mapped exp>) >)

(define (collect-set! e)
  (match e
    [(or (Var _) (Int _) (Bool _) (Void)) (set)]
    [(or (Allocate _ _) (GlobalValue _) (Collect _)) (set)]
    [(Prim op args) 
     (foldr (lambda (arg acc) (set-union acc (collect-set! arg))) (set) args)]
    [(Let x e t) (set-union (collect-set! e) (collect-set! t))]
    [(If e1 e2 e3)
     (set-union (collect-set! e1) (collect-set! e2) (collect-set! e3))]
    [(SetBang var expr) (set-union (set var) (collect-set! expr))]
    [(Begin es e) 
     (foldr (lambda (expr acc) (set-union acc (collect-set! expr))) (collect-set! e) es)]
    [(WhileLoop cnd e) (set-union (collect-set! cnd) (collect-set! e))]
    [(HasType expr _) (collect-set! expr)]))

(define (uncover-get!-exp set!-vars expr)
  (define (recurse e) (uncover-get!-exp set!-vars e))
  (match expr
    [(Var x) (if (set-member? set!-vars x) (GetBang x) expr)]
    [(or (Int _) (Bool _) (Void)) expr]
    [(or (Allocate _ _) (GlobalValue _) (Collect _)) expr]
    [(Prim op args) (Prim op (map recurse args))]
    [(Let x e t) (Let x (recurse e) (recurse t))]
    [(If e1 e2 e3) (If (recurse e1) (recurse e2) (recurse e3))]
    [(SetBang x e) (SetBang x (recurse e))]
    [(Begin es e) (Begin (map recurse es) (recurse e))]
    [(WhileLoop cnd e) (WhileLoop (recurse cnd) (recurse e))]
    [(HasType expr type) (HasType (recurse expr) type)]
    ))

  
(define (uncover-get! p)
  (match p
    [(Program info e)
     (Program info  (uncover-get!-exp (collect-set! e) e))]))

(define (atomic? e)
  (match e
    [(Var x) #t]
    [(Int n) #t]
    [(Bool b) #t]
    [_ #f]))

(define (split-atomic pred lst)
  (match lst
    ['() (values '() '())]
    [(cons a d)
     (if (pred a)
         (values '() lst)
         (let-values ([(before-split after-split) (split-atomic pred d)])
           (values (cons a before-split) after-split)))]))

(define (create-temp-expr ast)
  (let ([tmp-var (gensym "tmp")])
    (values
     tmp-var
     (list tmp-var (rco-exp ast)))))

(define (rco-atom exp1) 
  ; (display "rco-atm")
  ; (displayln exp1)
  (match exp1
    [(Var x) (values (Var x) '())]
    [(Int n) (values (Int n) '())]
    [(Bool b) (values (Bool b) '())]
    [(Void) (values (Void) '())]
    [(Let x e body)
     (let ([temp-name (gensym 'tmp)])
       (values 
          temp-name
          (list 
              temp-name 
              (rco-exp (Let x e body))
            )
        ))]
    [(Prim op es) (create-temp-expr exp1)]
    [(If cnd thn els) (create-temp-expr exp1)]
    [(SetBang var expr) (create-temp-expr exp1)]
    [(Begin es e) (create-temp-expr exp1)]
    [(WhileLoop cnd e) (create-temp-expr exp1)]
    [(GetBang x) 
      (let-values ([(val1 val2) (create-temp-expr exp1)])
        (values val1 val2)
      )
    ]
    [(or (Collect _) (Allocate _ _) (GlobalValue _)) (create-temp-expr exp1)] ;Ltup
    [_ (values exp1 '())]
  
  )
  ; (display "rco-atom end\n")
)

;; (rco-exp exp1) -> returns a monadic expression

(define (rco-exp exp1)
  (match exp1
    [(Var x) exp1]
    [(Int n) exp1]
    [(Bool x) exp1]
    [(Void) exp1]
    [(or (Collect _) (Allocate _ _) (GlobalValue _)) exp1] ;Ltup
    [(Let x e body) (Let x (rco-exp e) (rco-exp body))]
    [(If condition then-branch else-branch) (If (rco-exp condition) (rco-exp then-branch) (rco-exp else-branch))]
    [(Prim op es)
     (let-values ([(atomic-front complex-back) (split-atomic (lambda (e) (not (atomic? e))) es)])
       (match complex-back
         ['() (Prim op es)]
         [(cons complex-first complex-rest)
          (let-values ([(atm-exp bindings) (rco-atom complex-first)])
            (let-values ([(temp-var temp-bound-expr) (values (car bindings) (cadr bindings))])
              (let ([new-es (append atomic-front (list (Var temp-var)) complex-rest)])
                (Let atm-exp temp-bound-expr (rco-exp (Prim op new-es))))))]))]
    [(GetBang x) (Var x)]
    [(SetBang x e) (SetBang x (rco-exp e))]
    [(Begin es e) (Begin (map rco-exp es) (rco-exp e))]
    [(WhileLoop cnd e) (WhileLoop (rco-exp cnd) (rco-exp e))]
    [_ (error "rco-exp: unrecognized expression")]
    )
  )
;; remove-complex-opera* : Lvar -> Lvar^mon
(define (remove-complex-opera* p)
  (match p [(Program info e) (Program info (rco-exp e))]))

;----------------------------------------------------------------

;; explicate-control : Lvar^mon -> Cvar
(define basic-blocks '())
(define (create_block tail)
  (match tail
    [(Goto label) (Goto label)]
    [else
      (let ([label (gensym 'block)])
      (set! basic-blocks (cons (cons label tail) basic-blocks))
      (Goto label))]))

(define (explicate_effect e cont)
  (match e
    [(Var x) cont]
    [(Int n) cont]
    [(Bool n) cont]
    [(Void) cont]
    [(Let y rhs body)
     (explicate_assign rhs y (explicate_effect body cont))]
    [(Prim 'read es) (Seq e cont)]
    [(or (Collect _) (Allocate _ _) (GlobalValue _)) (Seq e cont)] ;Ltup
    [(Prim 'vector-set! es) (Seq e cont)]  ;Ltup
    [(Prim op es) cont]
    [(If cnd thn els)
     (let ([cont-goto (create_block cont)])
       (explicate_pred cnd
                       (explicate_effect thn cont-goto)
                       (explicate_effect els cont-goto)))]
    [(WhileLoop cnd body)
     (let* ([loop-label (gensym 'loop)]
            [cont-goto (create_block cont)]
            [loop-block (explicate_pred cnd
                                         (create_block (explicate_effect body (Goto loop-label)))
                                         (create_block cont-goto))])
       (set! basic-blocks (cons (cons loop-label loop-block) basic-blocks))
       (Goto loop-label))]
   [(Begin es body) (let ([bodyx (explicate_effect body cont)])
        (foldr explicate_effect bodyx es))]
    [(SetBang var rhs) (explicate_assign rhs var cont)]
    [else (error "explicate_effect unhandled case" e)]))


(define (explicate_pred cnd thn els)
  (match cnd
    [(Var x) 
    (IfStmt (Prim 'eq? (list (Var x) (Bool #t))) (create_block thn) (create_block els))
    ;(IfStmt (Var x) (create_block thn) (create_block els))
    ]
    [(Let x rhs body) (explicate_assign rhs x (explicate_pred body thn els))]
    [(Prim 'not (list e)) 
    (IfStmt (Prim 'eq? (list e (Bool #f))) (create_block thn) (create_block els))
    ;(IfStmt e (create_block els) (create_block thn))
    ]
    [(Prim op es) #:when (or (eq? op 'eq?) (eq? op '<) (eq? op '>) (eq? op '<=) (eq? op '>=))
    (IfStmt (Prim op es) (create_block thn)
                         (create_block els))]
    [(Prim op args) #:when (eq? op 'vector-ref)
        (define tmp-var (gensym "tmp"))
        (explicate_assign cnd tmp-var 
                          (IfStmt (Prim 'eq? (list (Var tmp-var) (Bool #t)))
                                  (create_block thn)
                                  (create_block els)))]
    [(Bool b) (if b thn els)]
    [(If cnd^ thn^ els^) (explicate_pred cnd^
                                        (explicate_pred thn^ thn els)
                                        (explicate_pred els^ thn els))]
    [else (error "explicate_pred unhandled case" cnd)]))

(define (explicate_tail e)
  (match e
    [(HasType expr t) (explicate_tail expr)]
    [(Var x) (Return (Var x))]
    [(Int n) (Return (Int n))]
    [(Bool b) (Return (Bool b))]
    [(Void) (Return (Void))]
    [(or (Collect _) (Allocate _ _) (GlobalValue _)) (Seq e (Return (Void)))] ;Ltup
    [(Let x rhs body) (explicate_assign rhs x (explicate_tail body))]
    [(Prim op es) (Return (Prim op es))]
    [(If cnd thn els) (explicate_pred cnd 
                                    (explicate_tail thn) (explicate_tail els))]
    [(Begin es body)  (let ([tailx (explicate_tail body)])
        (foldr explicate_effect tailx es))]
    [(SetBang var rhs) (explicate_assign rhs var (Return (Void)))]
    [(WhileLoop cnd body)
     (let* ([loop-label (gensym 'loop)]
            [loop-block (explicate_pred cnd
                                      (create_block (explicate_effect body (Goto loop-label)))
                                      (create_block (Return (Void))))])
       (set! basic-blocks (cons (cons loop-label loop-block) basic-blocks))
       (Goto loop-label))]
    [else (error 'explicate_tail "unexpected expression")]))

(define(explicate_assign e y cont)
  (match e
    [(Var x) (Seq (Assign (Var y) (Var x)) cont)]
    [(Int n) (Seq (Assign (Var y) (Int n)) cont)]
    [(Bool b) (Seq (Assign (Var y) (Bool b)) cont)]
    [(Void) (Seq (Assign (Var y) (Void)) cont)]
    [(Let x rhs body) (explicate_assign rhs x (explicate_assign body y cont))]
    [(Prim op es) (Seq (Assign (Var y) (Prim op es)) cont)]
    [(If cnd thn els) (explicate_pred cnd 
                                    (explicate_assign thn y cont) 
                                    (explicate_assign els y cont))]
    [(SetBang var rhs) (explicate_assign rhs var (Seq (Assign (Var y) (Void)) cont))]
    [(WhileLoop cnd body)
     (let* ([loop-label (gensym 'loop)]
            [cont-goto (create_block cont)]
            [loop-block (explicate_pred cnd
                                      (create_block (explicate_effect body (Goto loop-label)))
                                      (create_block (explicate_assign (Void) y cont-goto)))])
       (set! basic-blocks (cons (cons loop-label loop-block) basic-blocks))
       (Goto loop-label))]
    [(Begin es body) (let ([bodyx (explicate_assign body y cont)])
        (foldr explicate_effect bodyx es))]
    [(Collect n) (Seq (Collect n) cont)] ;Ltup
    [(GlobalValue v) (Seq (Assign (Var y) (GlobalValue v)) cont)] ;Ltup
    [(Allocate n type) (Seq (Assign (Var y) (Allocate n type)) cont)] ;Ltup
    [else (error 'explicate_assign "unexpected expression")]))

(define (explicate-control p)
  (set! basic-blocks '())
  (match p
    [(Program info e) (CProgram info (cons (cons 'start (explicate_tail e)) basic-blocks))]))



; ----------------------------------------------------------------


(define (Vector? v)
  (match v 
    [`(Vector ,vectorTypes ...) #t]
    [_ #f]
  )
)

(define (tag-generator type)
  (match type 
    [`(Vector ,vecTypes  ...) 
      (define masked-value  
          (let [(mask 0) (bit 1)]
            (for ([t vecTypes])
              (let [(tag (if (Vector? t) 1 0))]
                (set! mask (bitwise-ior mask (* tag bit)))
                (set! bit (arithmetic-shift bit 1))
              )
            )
            mask
          )
      )
      (bitwise-ior 1 (bitwise-ior (arithmetic-shift  masked-value 7) (arithmetic-shift (length vecTypes) 1)))
    ]
  )
)


; ; select-instructions : Cvar -> x86var

; all cases exactly from textbook pg 31
(define (atomic-optimization exp1)
  (match exp1
    [(Var x) (Var x)]
    [(Int i) (Imm i)]
    [(Bool b) (Imm (if b 1 0))] ;basically bools are encoded as 1 or 0
    [(Void) (Imm 0)]
    [_ exp1] ;includes [(ByteReg r) (ByteReg r)] [(Reg r) (Reg r)]
  )
)

(define (select-instructions-converter exp)
  ; (displayln "select-instructions-converter function started\n")
  ; (displayln exp)

  (match exp
    [(Assign v exp)
     (match exp
       [(? atomic? exp) (list (Instr 'movq (list (atomic-optimization exp) v)))]

       [(GlobalValue var) (list (Instr 'movq (list (Global var) v)))]

       [(Allocate len type) 
            (list 
              (Instr 'movq (list (Global 'free_ptr) (Reg 'r11)))
              (Instr 'addq (list (Imm (* 8 (add1 len))) (Global 'free_ptr)))
              (Instr 'movq (list (Imm (tag-generator type)) (Deref 'r11 0)))
              (Instr 'movq (list (Reg 'r11) (atomic-optimization v))))]
       [(Prim 'read '())   
            (list 
              (Callq 'read_int 0) (Instr 'movq (list (Reg 'rax) v)))]
       [(Prim 'vector-ref (list vector-name (Int idx)))
            (list
              (Instr 'movq (list (atomic-optimization vector-name) (Reg 'r11)))
              (Instr 'movq (list (Deref 'r11 (* 8 (+ idx 1))) (atomic-optimization v))))] ;8*n+1

       [(Prim 'vector-set! (list vector-name (Int idx) var))
            (list
              (Instr 'movq (list (atomic-optimization vector-name) (Reg 'r11)))
              (Instr 'movq (list (atomic-optimization var) (Deref 'r11 (* 8 (+ idx 1))))) ;8*n+1
              (Instr 'movq (list (Imm 0) (atomic-optimization v))))]

       [(Prim 'vector-length (list vector-name))
            (list
              (Instr 'movq (list (atomic-optimization vector-name) (Reg 'r11)))
              (Instr 'movq (list (Deref 'r11 0) (Reg 'rax)))
              (Instr 'sarq (list (Reg 'rax)))
              (Instr 'andq (list (Imm 63) (Reg 'rax)))
              (Instr 'movq (list (Reg 'rax) (atomic-optimization v))))]

       [(Prim op (list v1 v2))
        (cond
         [(eq? op '+) (list
                       (Instr 'movq (list (atomic-optimization v1) (Reg 'rax)))
                       (Instr 'addq (list (atomic-optimization v2) (Reg 'rax)))
                       (Instr 'movq (list (Reg 'rax) (atomic-optimization v))))]
         [(eq? op '-) (list
                       (Instr 'movq (list (atomic-optimization v1) (Reg 'rax)))
                       (Instr 'subq (list (atomic-optimization v2) (Reg 'rax)))
                       (Instr 'movq (list (Reg 'rax) (atomic-optimization v))))]
         [(eq? op 'eq?) (list
                         (Instr 'cmpq (list (atomic-optimization v2) (atomic-optimization v1)))
                         (Instr 'set (list 'e (ByteReg 'al)))
                         (Instr 'movzbq (list (ByteReg 'al) (atomic-optimization v))))]
         [(eq? op '<) (list
                       (Instr 'cmpq (list (atomic-optimization v2) (atomic-optimization v1)))
                       (Instr 'set (list 'l (ByteReg 'al)))
                       (Instr 'movzbq (list (ByteReg 'al) (atomic-optimization v))))]
         [(eq? op '>) (list
                       (Instr 'cmpq (list (atomic-optimization v2) (atomic-optimization v1)))
                       (Instr 'set (list 'g (ByteReg 'al)))
                       (Instr 'movzbq (list (ByteReg 'al) (atomic-optimization v))))]
         [(eq? op '<=) (list
                        (Instr 'cmpq (list (atomic-optimization v2) (atomic-optimization v1)))
                        (Instr 'set (list 'le (ByteReg 'al)))
                        (Instr 'movzbq (list (ByteReg 'al) (atomic-optimization v))))]
         [(eq? op '>=) (list
                        (Instr 'cmpq (list (atomic-optimization v2) (atomic-optimization v1)))
                        (Instr 'set (list 'ge (ByteReg 'al)))
                        (Instr 'movzbq (list (ByteReg 'al) (atomic-optimization v))))])]
       [(Prim '- (list v1)) (list
                             (Instr 'movq (list (atomic-optimization v1) (atomic-optimization v)))
                             (Instr 'negq (list (atomic-optimization v))))]
       [(Prim 'not (list v1)) (if (eq? v1 v)
                                  (list (Instr 'xorq (list (Imm 1) v)))
                                  (list
                                   (Instr 'movq (list (atomic-optimization v1) (atomic-optimization v)))
                                   (Instr 'xorq (list (Imm 1) (atomic-optimization v)))))]
       
      )]
    [(Collect noBytes) (list (Instr 'movq (list (Reg 'r15) (Reg 'rdi)))
                           (Instr 'movq (list (Imm noBytes) (Reg 'rsi)))
                           (Callq 'collect 2))]
    [(Prim 'vector-set! (list name (Int idx) x))
        (list
          (Instr 'movq (list (atomic-optimization name) (Reg 'r11)))
          (Instr 'movq (list (atomic-optimization x) (Deref 'r11 (* 8 (add1 idx)))))
        )]
    [(Prim 'read '()) (list (Callq 'read_int 0))]
  )
)


(define (select-instructions-tail tail seq)
  ; (display "select-instructions-tail function started\n")
  ; (display tail)
  (match tail
    [(Return exp) (append seq  (select-instructions-converter (Assign (Reg 'rax) exp))  (list (Jmp 'conclusion)))]
    [(Goto label) (append seq (list (Jmp label)))]
    [(IfStmt (Prim op (list v1 v2)) (Goto thn) (Goto els)) #:when (or (eq? op 'eq?) (eq? op '<) (eq? op '>) (eq? op '<=) (eq? op '>=)) 
      ; (display "is inside\n")
      (let ([cmp-instr (Instr 'cmpq (list (atomic-optimization v2) (atomic-optimization v1)))])
        (append seq
                (list cmp-instr)
                (cond
                  [(eq? op 'eq?) (list (JmpIf 'e thn))]
                  [(eq? op '<) (list (JmpIf 'l thn))]
                  [(eq? op '>) (list (JmpIf 'g thn))]
                  [(eq? op '>=) (list (JmpIf 'ge thn))]
                  [(eq? op '<=) (list (JmpIf 'le thn))])
                (list (Jmp els))))]
    [(Seq rest tail) (select-instructions-tail tail (append seq (select-instructions-converter rest)))]
    [else (error 'select-instructions-tail tail)])
)



(define (select-instructions p)
  (match p
  [(CProgram info blocks) (X86Program info (for/list ([block blocks]) (cons (car block) (Block '() (select-instructions-tail (cdr block) '())))))]
))
;----------------------------------------------------------------

; ;----------------------------------------------------------------


;; patch_instructions : x86var -> x86int
; (define (patch_instructions p)
;   (error "TODO: code goes here (patch_instructions)"))

(define (check-arg? argument)
  (match argument
    [(Deref reg off) #t]
    [(Imm n) (< 65536 n)]
    [_ #f]
  )
)

; (define (process-instr instruction args)
;   (match instruction
;     [(Instr name (list (? check-arg? first-arg) (Deref reg off)))
;      (list
;        (Instr 'movq (list first-arg (Reg 'rax)))
;        (Instr name (list (Reg 'rax) (Deref reg off)))
;      )]
;     [(Instr name (list (Deref reg off) (? check-arg? second-arg)))
;      (list
;        (Instr 'movq (list (Deref reg off) (Reg 'rax)))
;        (Instr name (list (Reg 'rax) second-arg))
;      )]
;     [_ (list instruction)]
;   ))
(define (patch-instruction instruction)
    (match instruction
      [(Instr 'movq (list a a)) '()]
      [(Instr name (list (? check-arg? first-arg) (Deref reg off)))
        (list
          (Instr 'movq (list first-arg (Reg 'rax)))
          (Instr name (list (Reg 'rax) (Deref reg off)))
        )]
      [(Instr name (list (Deref reg off) (? check-arg? second-arg)))
        (list
          (Instr 'movq (list (Deref reg off) (Reg 'rax)))
          (Instr name (list (Reg 'rax) second-arg))
        )]
       [(Instr 'cmpq (list a (Imm b)))
        (list
          (Instr 'movq (list (Imm b) (Reg 'rax)))
          (Instr 'cmpq (list a (Reg 'rax)))
        )]
      [(Instr 'movzbq (list a (Deref b num)))
        (list
          (Instr 'movzbq (list a (Reg 'rax)))
          (Instr 'movq (list (Reg 'rax) (Deref b num)))
        )]
      [_ (list instruction)]
    ; )

  ))
(define (patch_instructions p)
  (match p
    [(X86Program info blocks)
     (X86Program info 
        (for/list ([block blocks]) 
                  ( cons 
                    (car block) 
                    (match (cdr block)
                      [(Block info instructions)
                       (let ([updated-instructions (map (lambda (ins) (patch-instruction ins)) instructions)])
                            (Block info  (apply append updated-instructions))
                       )
                      ]
                    )
                  )
         )
      )   
    ]
  )
)

; ;----------------------------------------------------------------

;; prelude-and-conclusion : x86int -> x86int
; (define (prelude-and-conclusion p)
;   (error "TODO: code goes here (prelude-and-conclusion)"))

(define (round-16 n)
  (if (equal? 0 (modulo n 16)) n (* 16 (+ (quotient n 16) 1)))
)

(define (generate-prelude info)
  (let* ([main-os (if (eq? (system-type 'os) 'macos) '_main 'main)]
         [used-callees (set->list (dict-ref info 'used_callee))]
         [callee-save-instructions (map (lambda (var) (Instr 'pushq (list (Reg var)))) used-callees)]
         [adjusted-stack-space (- (round-16 (+ (* 8 (length used-callees))
                                               (dict-ref info 'stack-space)))
                                  (* 8 (length used-callees)))]
        )
        (list (cons main-os (Block '() (append 
                                          (list (Instr 'pushq (list (Reg 'rbp)))
                                                (Instr 'movq (list (Reg 'rsp) (Reg 'rbp)))) 
                                          callee-save-instructions 
                                          (list (Instr 'subq (list (Imm adjusted-stack-space) (Reg 'rsp)))
                                                (Instr 'movq (list (Imm 16384) (Reg 'rsi)))
                                                (Instr 'movq (list (Imm 16384) (Reg 'rdi)))
                                                (Callq 'initialize 2)
                                                (Instr 'movq (list (Global 'rootstack_begin) (Reg 'r15)))
                                                (Instr 'movq (list (Imm 0) (Deref 'r15 0)))
                                                (Instr 'addq (list (Imm (round-16 (* 8 (dict-ref info 'num-root-spills )))) (Reg 'r15)))
                                                (Jmp 'start)
                                          )
                                        ))))))

(define (generate-conclusion info)
  (let* ([used-callees (reverse (set->list (dict-ref info 'used_callee)))]
         [stack-adjustment (- (round-16 (+ (* 8 (length used-callees))
                                           (dict-ref info 'stack-space)))
                              (* 8 (length used-callees)))
         ]
         [restore-callees (map (lambda (var) (Instr 'popq (list (Reg var)))) used-callees)]
        )
        (list (cons 'conclusion (Block '() (append 
                                              (list (Instr 'addq (list (Imm stack-adjustment) (Reg 'rsp))))
                                              (list (Instr 'subq (list (Imm (round-16 (* 8 (dict-ref info 'num-root-spills)))) (Reg 'r15))))
                                              restore-callees
                                              (list (Instr 'popq (list (Reg 'rbp)))
                                                    (Retq)
                                              )
                                           ))))))

;; prelude-and-conclusion : x86 -> x86
(define (prelude-and-conclusion p)
  (match p
    [(X86Program info blocks)
     (X86Program info (append (generate-prelude info)
                              blocks
                              (generate-conclusion info)))]))


; ;----------------------------------------------------------------


; ; Assignment 4 

(define (pairList->FirstSet listVar)
  ; (println listVar)
  (cond
    [(empty? listVar) (set) ]
    [else (set-add (pairList->FirstSet (cdr listVar)) (car (car listVar)))]
  )
)
; ;----------------------------------------------------------------

; ; Liveliness analysis
; ;uncover live : x86 -> x86
(define blocklabels->blockLiveness (make-hash))


(define (init-sets-atomic atm)
  (match atm
    [(Var x) (set x)]
    [(Reg reg) (set reg)]
    [(Deref reg off) (set reg)]
    [(ByteReg b) (set b)]
    [_ (set)]
  )
)
(define (var-regName atm)
  (match atm
    [(Var x) x]
    [(Reg reg) reg]
    [(Deref reg off) reg]
    [(ByteReg b) b]
    [_ (void)]
  )
)

(define (readWriteSet instr read-bool?)
  (match instr
    [(Callq label num-args)
     (if read-bool?
        (set-union (init-sets-atomic label) (vector->set (vector-take arg-registers num-args)))
        (caller-save-for-alloc))] 
    [(Instr 'movq (list src dest))
     (if read-bool?
         (init-sets-atomic src)
         (init-sets-atomic dest))]
    [(Instr 'movzbq (list src dest)) 
     (if read-bool?
         (set) ;src is EFLAGS register
         (init-sets-atomic dest))]
    [(Instr 'set _) (set)]
    [(Jmp 'conclusion)
     (if read-bool?
         (set 'rax 'rsp)
         (set))]
    [(Jmp label) (set)]
    [(JmpIf cc label) (set)]
    [(Instr 'cmpq args) 
      (if read-bool?
         (foldr set-union (set) (map init-sets-atomic args)) 
         (set))
    ]
    [(Instr _ args)
     (if read-bool?
         (foldr set-union (set) (map init-sets-atomic args)) 
         (init-sets-atomic (last args)))] 
    [_ (set)])) 

(define (uncover-live-instrs instrs label->live live-after-list)
  (match instrs
    ['() live-after-list]
    [(cons first-instr rest-instrs)
     (let* ([read-vars (readWriteSet first-instr #t)]
            [written-vars (readWriteSet first-instr #f)]
            [new-live-after (match first-instr
                              ; [(Jmp 'conclusion) (set 'rax 'rsp)]
                              ; [(Jmp label) (hash-ref label->live label)]
                              ; [(JmpIf cc label) 
                              ;  (set-union (car live-after-list) 
                              ;  (hash-ref label->live label))
                              ; ]
                              [(Jmp 'conclusion) (car live-after-list)]
                              [(Jmp label)  (car live-after-list)]
                              [(JmpIf cc label) 
                               (car live-after-list)
                              ]
                              [_ 
                                (set-union 
                                  (set-subtract (car live-after-list) written-vars) 
                                  read-vars)
                              ]
                            )
            ])
       (uncover-live-instrs rest-instrs label->live (cons new-live-after live-after-list)))]))

(define (uncover-live-block block blockLabel live-after-set blockLiveness label->live)
  ; (displayln "(uncover-live-block) started") 
  ; (displayln block)
  ; (displayln blockLabel)
  ; (displayln live-after-set)
  ; (displayln blockLiveness)
  (match block
    [(Block info instrs)
     (define new-LiveafterList (uncover-live-instrs (reverse instrs) label->live (list live-after-set)))
    ;  (displayln new-LiveafterList)
     (hash-set! label->live blockLabel (car new-LiveafterList))
     (  Block 
        (dict-set info 'live-after (cdr new-LiveafterList)) 
        instrs
     )
    ]
  )
)

(define (analyze_dataflow G transfer bottom join blockLiveness label->live)
  (define mapping (make-hash))
  (for ([v (in-vertices G)])
    (hash-set! mapping v bottom))
  (define worklist (make-queue))
  (for ([v (in-vertices G)])
    (enqueue! worklist v))
  (define trans-G (transpose G))
  (while (not (queue-empty? worklist))
         (define node (dequeue! worklist))
         (define input (for/fold ([state bottom])
                                 ([pred (in-neighbors trans-G node)])
                         (join state (hash-ref mapping pred))))
        ;  (displayln node)
        ;  (displayln input)
        ;  (displayln blockLiveness)
        ;  (displayln label->live)
         (define output (transfer node input blockLiveness label->live))
        ;  (displayln "(transfer node input blockLiveness label->live)")
        ;  (displayln output)
        ;  (displayln mapping)
        ;  (displayln (hash-ref mapping node))
         (cond [(not (equal? output (hash-ref mapping node)))
                (hash-set! mapping node output)
                (for ([v (in-neighbors G node)])
                  (enqueue! worklist v))]))
  mapping)

(define (uncover-live-blocklabel blocklabel live-after-set blockLiveness label->live)
  (if (eq? blocklabel 'conclusion)
      (set 'rax 'rsp)
      (let ([block (hash-ref blockLiveness blocklabel)])
        (define update-block (uncover-live-block block blocklabel live-after-set blockLiveness label->live))
        (hash-set! blockLiveness blocklabel update-block)
        (hash-ref label->live blocklabel))))

(define (uncover-live-blockList blockList mutligraphCFG label->live)
  (define transposeCFG (transpose mutligraphCFG))
  (define blockLiveness (make-hash))
  (for ([blockvar blockList])
      (match blockvar
        [(cons blockLabel block) (hash-set! blockLiveness blockLabel block)]))

  (analyze_dataflow transposeCFG uncover-live-blocklabel (set) set-union blockLiveness label->live) 
  (hash->list blockLiveness)
)





(define (controlFlowGraph blockList)
  (define (outgoingLabels block) 
    (match block
      [(Block info instructionList) 
        (apply set-union (for/list ([instruction instructionList]) (outgoingLabels instruction)))
      ]
      [(Jmp 'conclusion) (set)]
      [(Jmp label) (set label)]
      [(JmpIf cc label) (set label)]
      [_ (set)]
    )
  )
  (define edgeList (for*/list ([(label_u block) (in-dict blockList)]
                               [label_v (outgoingLabels block)])
                              (list label_u label_v)  
                   ))
  ; (display edgeList)
  (define mutligraphCFG (make-multigraph edgeList))
  (for ([label (in-dict-keys blockList)]) (add-vertex! mutligraphCFG label))
  mutligraphCFG
)

(define (uncover_live p)
  (match p
    [(X86Program info blockList)
     (define mutligraphCFG (controlFlowGraph blockList))
     (define label->live (make-hash))
    ;  (display "Done\n")
     (X86Program info (uncover-live-blockList blockList mutligraphCFG label->live))
    ]
  )
)

; ;----------------------------------------------------------------

; ; build_interference
      ; Implement the compiler pass named build_interference 
      ; according to the algorithm suggested here.
      ; We recommend using the Racket graph package to create and inspect the interference graph.
      ; The output graph of this pass should be stored in the info field of the program, 
      ; under the key conflicts

(define locals-types-Var (mutable-set))


; Add vertices from list/set
; stack-upd is used to update stack pointer value:
(define (stack-upd val) (+ val 8))

(define (generate-locations locals-types env cnt)
  (match locals-types
    ['() (values env cnt)]
    [(cons (cons var 'Integer) rest)
      (let ([new-cnt (stack-upd cnt)])
        (generate-locations rest (dict-set env var new-cnt) new-cnt))]
    )
  )
(define (add-vertices graphVar listVar)
  (for ([listElementVar listVar])
       (add-vertex! graphVar listElementVar)
  )
)

; 2. For any other instruction Ik, for every d ∈ W(k) and every v ∈ Lafter(k), if v != d, add
; the edge (d, v).

(define (addEdge-!movq graphVar liveAfter writeSetVar)
  (for ([tempVar1 writeSetVar])
    (for ([tempVar2 liveAfter])
      (when (not (equal? tempVar1 tempVar2))
          (add-edge! graphVar tempVar1 tempVar2)
      )
    )
  )
)

; 1. If instruction Ik is a move instruction of the form movq s, d, then for every
; v ∈ Lafter(k), if v 6 = d and v 6 = s, add the edge (d, v).
; 2. For any other instruction Ik, for every d ∈ W(k) and every v ∈ Lafter(k), if v != d, add
; the edge (d, v).

(define (addVertices-InferenceGraph graphVar blocksVar)
  (for/list  ([(labelVar blockVar) (in-dict blocksVar)])
    (cons labelVar
      (match blockVar
        [ (Block info instructionsVar)
          (begin
            (for ( [instruction instructionsVar])
              (match instruction
                [(Instr op args)
                (for ([arg args])
                  (if (not (Imm? arg))
                      (begin
                        ; (display "arg:")
                        ; (displayln arg)
                        (add-vertex! graphVar (var-regName arg))
                        ; (display " (get-vertices graphVar):")
                        ; (displayln (get-vertices graphVar))
                        (set-add! locals-types-Var (var-regName arg))
                        ; (display " (locals-types-Var):")
                        ; (displayln locals-types-Var)
                      )
                      void))]
                  [_ void])))]))))

(define (add-tuple-edges G s1 locals-types)
  (for ([u s1])
    (cond
      [(and (not (set-member? (set-union caller-save callee-save) u)) (Vector? (dict-ref locals-types u)))
          (addEdge-!movq G (set (atomic-optimization u)) (set->list callee-save))])))



(define (addEdges-InferenceGraph graphVar blocksVar locals-type)
  (for/list  ([(labelVar blockVar) (in-dict blocksVar)])
    (cons labelVar
      (match blockVar
        [ (Block info instructionsVar)
          (begin
            (for/list ( [instruction instructionsVar]
                        [liveAfter-instr  (dict-ref info 'live-after)]
                      )
                      (match instruction
                        [ (Instr 'movq (list src dest))
                            (for  ([tempVar liveAfter-instr])
                                  (cond [(and (not (equal? (var-regName src) tempVar)) 
                                              (not (equal? (var-regName dest) tempVar))
                                         ) 
                                         (add-edge! graphVar (var-regName dest) tempVar)
                                        ]
                                  )
                                 
                            )
                        ]
                        [ (Instr 'movzbq (list src dest))
                            (for  ([tempVar liveAfter-instr])
                                  (cond [(and (not (equal? (var-regName src) tempVar)) 
                                              (not (equal? (var-regName dest) tempVar))
                                         ) 
                                         (add-edge! graphVar (var-regName dest) tempVar)
                                        ]
                                  )
                                 
                            )
                        ]
                        [ (Instr name args) 
                            (addEdge-!movq graphVar liveAfter-instr (readWriteSet instruction #f))
                        ]
                        [(Callq addr num-args)
                            (addEdge-!movq graphVar liveAfter-instr (set->list (caller-save-for-alloc))) 
                            (addEdge-!movq graphVar liveAfter-instr (readWriteSet instruction #f))
                            (add-tuple-edges graphVar liveAfter-instr locals-type)
                        ]
                        [(IndirectCallq addr num-args) 
                            (addEdge-!movq graphVar liveAfter-instr (set->list (caller-save-for-alloc))) 
                            (add-tuple-edges graphVar liveAfter-instr locals-type)
                        ]
                        [(Instr 'set _) '()]
                        [ _  
                            (addEdge-!movq graphVar liveAfter-instr (readWriteSet instruction #f))
                        ]
                      )
            )
            (Block (dict-remove info 'live-after) instructionsVar)
          )
        ]
      )
    )
  )
)




(define (build_interference p)
  (match p
    [(X86Program info blocks)
      (define interferenceGraph (unweighted-graph/undirected '()))
      (add-vertices interferenceGraph (pairList->FirstSet (dict-ref info 'locals-types)))
      ; (set-clear! locals-types-Var)
      ; ; (display "locals-types-Var:")
      ; ; (displayln locals-types-Var)
      ; (addVertices-InferenceGraph interferenceGraph blocks)
      ; (display "locals-types-Var:")
      ; (displayln locals-types-Var)
      ;registers  from ./utilities.rkt -> A set of registers
      (add-vertices interferenceGraph registers)
      (let (  [updatedBlocks (addEdges-InferenceGraph  interferenceGraph blocks (dict-ref info 'locals-types))]
              [updatedInfo (dict-set info 'conflicts interferenceGraph)])
          ;  (display "locals-types-Var:")
          ;  (displayln locals-types-Var)
          ;  (displayln " (get-vertices interferenceGraph):")
          ;  (displayln (get-vertices interferenceGraph))
           (X86Program updatedInfo updatedBlocks))]))



; ;----------------------------------------------------------------

; allocate_registers
;     Implement the allocate_registers pass.
;     Create five programs that exercise all aspects of the register allocation algorithm, 
;         including spilling variables to the stack.
;     Replace `assign_homes` in the list of passes in the run-tests.rkt script 
;        with the three new passes: 
;            1. `uncover_live`, 
;            2. `build_interference`
;            3. `allocate_registers`.
;     Temporarily remove the call to `compiler-tests`.
;     Run the script to test the register allocator.
; Saturation Definitions: 
;   saturation(u) = {c | ∃v.v ∈ adjacent(u) and color(v) = c};

; Algorithm: DSATUR
;   Input: A graph G
;   Output: An assignment color[v] for each vertex v ∈ G
;
;   Algorithm:
;     W ← vertices(G)
;     while W != ∅ do
;       pick a vertex u from W with the highest saturation,
;          breaking ties randomly
;       find the lowest color c that is not in {color[v] : v ∈ adjacent(u)}
;       color[u] ← c
;       W ← W – {u}

; Registers and number for their use;
;   Used:
;     0: rcx, 1: rdx, 2: rsi, 3: rdi, 4: r8, 5: r9,
;     6: r10, 7: rbx, 8: r12, 9: r13, 10: r14
;   Not-Available:
;     -1: rax, -2: rsp, -3: rbp, -4: r11, -5: r15
;   Stack
;     Larger indices >=11

; ;----------------------------------------------------------------
; from ./utilities.rkt
(define (reg-colors)
  (define register-colors '((rax . -1) (rsp . -2) (rbp . -3) (r11 . -4)
                                       (r15 . -5) (__flag . -6)))
  (for ([r registers-for-alloc]
        [i (in-naturals)])
    (set! register-colors (cons (cons r i) register-colors)))
  register-colors)

; ;----------------------------------------------------------------

(define (listPairs->hashset pairsVar boolReverese)
  (define hash-setVar (make-hash))
  (for ([pairVar pairsVar])
    (if  boolReverese
          (hash-set! hash-setVar (cdr pairVar) (car pairVar))
          (hash-set! hash-setVar (car pairVar) (cdr pairVar))
    )
  )
  hash-setVar
)

; DSatur 

(define (color_graph graphVar variablesVar variablesVarFull)
  ;reg-colors from ./utilities.rkt -> Define register colors (List of Pairs)
  ;registers  from ./utilities.rkt -> A set of registers
  (define colorHash (listPairs->hashset (reg-colors) #f))
  (define registerHash (listPairs->hashset (reg-colors) #t))
  (define saturationSet (make-hash))
  (define graphVarRegSet (list->set (get-vertices graphVar)))
  (define graphRegSet (set-intersect graphVarRegSet registers))
  (define graphVarSet (set-intersect graphVarRegSet variablesVar))
  (define calleeSaveUsed (mutable-set))
  ; (display "graphVarRegSet:")
  ; (displayln graphVarRegSet)
  ; (display "graphRegSet")
  ; (displayln graphRegSet)
  ; (display "graphVarSet")
  ; (displayln graphVarSet)
  (define priorityQueue 
    (make-pqueue 
      (lambda (var1 var2)
        ( > 
          (set-count (hash-ref saturationSet var1)) 
          (set-count (hash-ref saturationSet var2))
        )
      )
    )
  )

  (define pqHandle (make-hash))

  ;Intialzing the saturationSet 
  (for ([vertexVar graphVarRegSet])
    (hash-set! saturationSet vertexVar (set))
  )

  ;Intialzing the priorityQueue
  (for ([vertexVar graphVarSet])
    (hash-set! pqHandle vertexVar (pqueue-push! priorityQueue vertexVar))
  )

  (define (updateNeighbours vertexVar colorVar)
    (for ([neighbourVar (get-neighbors graphVar vertexVar)])
      (when (set-member? graphVarSet neighbourVar)
        (let ([neighbourSaturationSet (hash-ref saturationSet neighbourVar)])  
            (define currentSetSize (set-count neighbourSaturationSet))
            (hash-set! 
              saturationSet 
              neighbourVar 
              (set-add neighbourSaturationSet colorVar)
            )
            (when
              (< currentSetSize (set-count neighbourSaturationSet))
              (pqueue-decrease-key! priorityQueue (hash-ref pqHandle neighbourVar))
            )
        )
      )
    )
  )  

  (define stack-spills 0)
  (define root-stack-spills 0)
  (define offset (make-hash))
  (define (is-var? r)(not (set-member? graphRegSet r)))
  (for ([var variablesVarFull]) 
    (cond
      [(Vector? (car var)) 
        (cond [(> root-stack-spills 10) (hash-set! offset (car var) root-stack-spills)])
        (set! root-stack-spills (+ root-stack-spills 1))
      ]
      [(and (is-var? var) (not (Vector? var))) 
        (cond [(> stack-spills 10) (hash-set! offset (car var) stack-spills)])
        (set! stack-spills (+ stack-spills 1))
      ]
  ))


  ; Update the saturationSet and priorityQueue for Registers
  (for ([vertexVar graphRegSet])
    (updateNeighbours vertexVar (hash-ref colorHash vertexVar))
  )

  (define (findColor setVar colorPred)
    (cond
      [(set-member? setVar colorPred)
        (findColor setVar (+ 1 colorPred))]
      [else colorPred]
    )
  )

  (define (colorGraph)
    (cond
      [(> (pqueue-count priorityQueue) 0)
       (let ([vertex (pqueue-pop! priorityQueue)])
        (let ([colorVar (findColor (hash-ref saturationSet vertex) 0)])
         (hash-set! colorHash vertex colorVar)
         (updateNeighbours vertex colorVar)
         (when 
          (and (>= colorVar 7) (<= colorVar 10))
          (set-add! calleeSaveUsed (hash-ref registerHash colorVar))
         )
        )
       (colorGraph)
       )
      ]
      [else colorHash]
    )
  )
  (values (colorGraph) calleeSaveUsed stack-spills root-stack-spills offset)
)


(define (RegStackUpd colorCode)
  (define registerHash (listPairs->hashset (reg-colors) #t))
  (if (<= colorCode 10)
      (Reg (hash-ref registerHash colorCode))
      (Deref 'rbp (- (* 8 (- colorCode 6) )))
  )
)
(define (assignStackRegHomes colorHash blocksVar)
  (for/list  ([(labelVar blockVar) (in-dict blocksVar)])
    (cons labelVar
      (match blockVar
        [(Block info instructionsVar)
          (Block info
            (for/list ([instruction instructionsVar])
              (match instruction
                [ (Instr 'set _) instruction]
                [ (Instr name argument*)
                  (Instr name 
                    (for/list ([argument  argument*])
                      (match argument
                        [(Imm _) argument]
                        [(Reg _) argument]
                        [(ByteReg _) argument]
                        [(Var v) (RegStackUpd (hash-ref colorHash v))]
                        [_ argument]
                      )
                    )
                  )
                ]
                [_ instruction]
              )
            )
          )
        ]
        [_ blockVar]
      )
    )
  )
)


(define (stackSpaceFind colorHash variablesVar)
  (define stackspace 0)
  ; (display "colorHash:")
  ; (displayln colorHash)
  (for [(variable variablesVar)]
    (let ([stackCode (- (hash-ref colorHash variable) 10)])
      (when 
      (< stackspace stackCode)
      (set! stackspace stackCode)
      )
    )
  )
  stackspace
)

(define (allocate_registers p)
  (match p
    [(X86Program info blocks)
      (define-values 
        (colorHash calleeSaveUsed stack-spills root-stack-spills offset) 
        (color_graph 
          (dict-ref info 'conflicts) 
          ; locals-types-Var
          (pairList->FirstSet (dict-ref info 'locals-types))
          (dict-ref info 'locals-types)
        )
      )
      (define updatedInfoUsedCallee (dict-set info 'used_callee calleeSaveUsed))
      (define updatedBlocks (assignStackRegHomes colorHash blocks))
      (define updatedStackSpace 
        (* 8 (stackSpaceFind colorHash (pairList->FirstSet (dict-ref info 'locals-types)))))
      ; (define updatedInfo1 (dict-set updatedInfoUsedCallee 'stack-space updatedStackSpace))
      (define updatedInfo1 (dict-set updatedInfoUsedCallee 'offset offset))
      (define updatedInfo2 (dict-set updatedInfo1 'num-root-spills  root-stack-spills))
      (define updatedInfo3 (dict-set updatedInfo2 'stack-space updatedStackSpace))
      (X86Program updatedInfo3 updatedBlocks)
      ; (X86Program info updatedBlocks)
    ]))


; ;----------------------------------------------------------------


;; Define the compiler passes to be used by interp-tests and the grader
;; Note that your compiler file (the file that defines the passes)
;; must be named "compiler.rkt"
(define compiler-passes
  `(
     ;; Uncomment the following passes as you finish them.

    ;----------------------------------------------------------------
     ;Lvar "compiler
    ;  ("uniquify" ,uniquify ,interp-Lvar ,type-check-Lvar)
    ;  ("remove complex opera*" ,remove-complex-opera* ,interp-Lvar ,type-check-Lvar)
    ;  ("explicate control" ,explicate-control ,interp-Cvar ,type-check-Cvar)
    ;  ("instruction selection" ,select-instructions ,interp_pseudo-x86-0)
    ;  ("uncover live" ,uncover_live ,interp-x86-0)
    ;  ("build interference", build_interference, interp-x86-0)
    ;  ("allocate registers", allocate_registers, interp-x86-0)
    ; ;  ("assign homes" ,assign-homes ,interp_pseudo-x86-0)
    ;  ("patch instructions" ,patch_instructions ,interp-x86-0)
    ;  ("prelude-and-conclusion" ,prelude-and-conclusion ,interp-x86-0)
    ;----------------------------------------------------------------

    ;----------------------------------------------------------------
     ;Lif "compiler
    ; ("shrink",shrink ,interp-Lif ,type-check-Lif)
    ; ("uniquify" ,uniquify ,interp-Lif ,type-check-Lif)
    ; ("remove complex opera*" ,remove-complex-opera* ,interp-Lif,type-check-Lif)
    ; ("explicate control" ,explicate-control ,interp-Cif ,type-check-Cif)
    ; ("instruction selection" ,select-instructions ,interp-x86-1)
    ; ("uncover_live",uncover_live,interp-pseudo-x86-1)
    ; ("build_interference",build_interference,interp-pseudo-x86-1)
    ; ("allocate_registers",allocate_registers,interp-pseudo-x86-1)
    ; ("patch_instructions",patch_instructions,interp-x86-1);interp-pseudo-x86-1)
    ; ("prelude-and-conclusion" ,prelude-and-conclusion ,interp-x86-1);interp-pseudo-x86-1)
    ;----------------------------------------------------------------

    ;----------------------------------------------------------------
    ;Lwhile "compiler
    ; ("shrink" ,shrink, interp-Lwhile,type-check-Lwhile)
    ; ("uniquify" ,uniquify ,interp-Lwhile,type-check-Lwhile)
    ; ("uncover get!" ,uncover-get!, interp-Lwhile,type-check-Lwhile)
    ; ("remove complex opera*" ,remove-complex-opera* ,interp-Lwhile,type-check-Lwhile)
    ; ("explicate control" ,explicate-control ,interp-Cwhile,type-check-Cwhile)
    ; ("instruction selection" ,select-instructions ,#f)
    ; ("uncover live" ,uncover_live ,#f)
    ; ("build interference graph" ,build_interference ,#f)
    ; ("allocate registers" ,allocate_registers ,#f)
    ; ("patch instructions" ,patch_instructions ,#f)
    ; ("prelude-and-conclusion" ,prelude-and-conclusion ,#f)
    ;----------------------------------------------------------------

    ;----------------------------------------------------------------
    ;Ltup 
    ("shrink" ,shrink, interp-Lvec ,type-check-Lvec)
    ("uniquify" ,uniquify ,interp-Lvec ,type-check-Lvec-has-type);ype-check-Lvec);
    ("expose_allocation",expose_allocation,interp-Lvecof-prime,type-check-Lvec)
    ("uncover get!" ,uncover-get!, interp-Lvecof-prime ,type-check-Lvec)
    ("remove complex opera*" ,remove-complex-opera* ,interp-Lvec-prime ,type-check-Lvec)
    ("explicate control" ,explicate-control ,interp-Cvec ,type-check-Cvec)
    ("instruction selection" ,select-instructions ,interp-pseudo-x86-2)
    ("uncover live" ,uncover_live,interp-pseudo-x86-2)
    ("build interference graph" ,build_interference,interp-pseudo-x86-2)
    ("allocate registers" ,allocate_registers,interp-pseudo-x86-2)
    ("patch instructions" ,patch_instructions,interp-x86-2)
    ("prelude-and-conclusion" ,prelude-and-conclusion ,interp-x86-2)
    ))
; ;---------------------------------------------------------------

; Garbage

; (define (variables-in-instruction instr read-bool?)
;   (match instr
;     [(Instr 'movq (list src _)) (if read-bool? (init-sets-atomic src) (set))]
;     [(Instr _ args) (foldr set-union (set) (map init-sets-atomic args))]
;     [(Jmp 'conclusion) (if read-bool? (set 'rax 'rsp) (set))]
;     [_ (set)]))

;book(Uniquify):
; (define (uniquify_exp env)
;    (lambda (e)
;       (match e
;          [(Var x) ___]
;          [(Int n) (Int n)]
;          [(Let x e body) ___]
;          [(Prim op es)
;             (Prim op (for/list ([e es]) ((uniquify_exp env) e)))])))
; (define (uniquify p)
;    (match p
;       [(Program '() e) (Program '() ((uniquify_exp '()) e))]))
;; TODO: this function currently does nothing. Your code goes here


; (define (writeSet Instruction)
;   (match Instruction
;     [(Callq label num-args) (caller-save-for-alloc)] 
;     [(Instr name args) (init-sets-atomic (last args))]
;     [_ (set)]
;   )
; )

; ;----------------------------------------------------------------

; (define (uncover-live p)
;   (match p
;     [(X86Program info blist)
;      (X86Program info (for/list ([(labelVar blockVar) (in-dict blist)]) 
;                                 (cons labelVar (uncover-live-block blockVar))
;                       )
;      )
;     ]
;   )
; )


;; explicate-control : Lvar^mon -> Cvar

; (define (explicate_tail e)
;   (match e
;     [(Var x) (Return (Var x))]
;     [(Int n) (Return (Int n))]
;     [(Let x rhs body) (explicate_assign rhs x (explicate_tail body))]
;     [(Prim op es) (Return (Prim op es))]
;     [else (error 'explicate_tail "unexpected expression")]))

; (define(explicate_assign e y cont)
;   (match e
;     [(Var x) (Seq (Assign (Var y) (Var x)) cont)]
;     [(Int n) (Seq (Assign (Var y) (Int n)) cont)]
;     [(Let x rhs body) (explicate_assign rhs x (explicate_assign body y cont))]
;     [(Prim op es) (Seq (Assign (Var y) (Prim op es)) cont)]
;     [else (error 'explicate_assign "unexpected expression")]))

; (define (explicate-control p)
;   (match p
;     [(Program info e) (CProgram info (list (cons 'start (explicate_tail e))))]))



; ----------------------------------------------------------------


; ; select-instructions : Cvar -> x86var

; all cases exactly from textbook pg 31
; (define (atomic-optimization exp)
;   (match exp
;     [(Var x) (Var x)]
;     [(Int i) (Imm i)]
;     )
;   )

; (define (select-instructions-converter exp)
;   (match exp
;     [(Assign v exp)
;      (match exp
;        [(? atomic? exp) (list (Instr 'movq (list (atomic-optimization exp) v)))]
;        [(Prim 'read '()) (list (Callq 'read_int 0) (Instr 'movq (list (Reg 'rax) v)))]
;        [(Prim op (list v1 v2)) (let ([assembly_l1 (Instr 'movq (list (atomic-optimization v1) (Reg 'rax)))]
;                                      [assembly_l2 (Instr (if (eq? op '+) 'addq 'subq) (list (atomic-optimization v2) (Reg 'rax)))]
;                                      [assembly_l3 (Instr 'movq (list (Reg 'rax) v))])
;                                   (list assembly_l1 assembly_l2 assembly_l3))]
;        [(Prim '- (list v1)) (list (Instr 'movq (list (atomic-optimization v1) v))
;                                   (Instr 'negq (list  v)))]
;     )]
;   )
; )
; (define (select-instructions-tail tail seq)
;   (match tail
;     [(Return exp) (append seq (select-instructions-converter (Assign (Reg 'rax) exp)) (list (Jmp 'conclusion)))]
;     [(Seq rest tail) (select-instructions-tail tail (append seq (select-instructions-converter rest)))]
;     )
;   )
; (define (select-instructions p)
;   (match p
;     [(CProgram info (list (cons label exp))) (X86Program info (list (cons label (Block '() (select-instructions-tail exp '())))))]
; ))


; ;----------------------------------------------------------------



;; assign-homes : x86var -> x86var






; (define (instr-update-homes env)
;   (lambda (instr)
;     (match instr
;       [(Instr name args) (Instr name (map (lambda (var)
;                                             (match var
;                                               [(Var v) (Deref 'rbp (- (dict-ref env v)))]
;                                               [_ var])) 
;                                       args))]
;       [_ instr])))

; (define (assign-homes p)
;   (match p
;     [(X86Program info (list (cons label (Block '() instructions))))
;      (let-values
;         ([(env cnt) (generate-locations (dict-ref info 'locals-types) '() 0)])
;         (X86Program (dict-set info 'stack-space cnt)
;                     (list (cons label
;                                (Block '()
;                                       (map (lambda (ins) ((instr-update-homes env) ins)) instructions)
;                                       )))))]
;     )
; )

; ;----------------------------------------------------------------
