#lang racket
(require racket/set racket/stream)
(require racket/fixnum)
(require "interp-Lint.rkt")
(require "interp-Lvar.rkt")
(require "interp-Cvar.rkt")
(require "type-check-Lvar.rkt")
(require "type-check-Cvar.rkt")
(require "utilities.rkt")
(require "interp.rkt")
(provide (all-defined-out))

;----------------------------------------------------------------

;; uniquify : Lvar -> Lvar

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

(define (uniquify-exp env)   
  (lambda (e)
    (match e
      [(Var x) (Var (dict-ref env x))]
      [(Int n) (Int n)]
      [(Let x e body)
        (let ([new-x (gensym x)])
          (let ([new-env (dict-set env x new-x)])
            (Let 
              new-x 
              ((uniquify-exp env) e) 
              ((uniquify-exp new-env) body)
            )))]
      [(Prim op es)
       (Prim op (for/list ([e es]) ((uniquify-exp env) e)))])))

;; uniquify : Lvar -> Lvar
(define (uniquify p)
  (match p
    [(Program info e) (Program info ((uniquify-exp '()) e))]))

;----------------------------------------------------------------

;; remove-complex-opera* : Lvar -> Lvar^mon

;; (rco-atom exp1) -> returns a 2 values 
;;               ->(<atm exp> pair (<temp_var>,<mapped exp>) >)

(define (atomic? e)
  (match e
    [(Var x) #t]
    [(Int n) #t]
    [_ #f]))

(define (split-atomic pred lst)
  (match lst
    ['() (values '() '())]
    [(cons a d)
     (if (pred a)
         (values '() lst)
         (let-values ([(before-split after-split) (split-atomic pred d)])
           (values (cons a before-split) after-split)))]))
           
(define (rco-atom exp1) 
  (match exp1
    [(Var x) (values (Var x) '())]
    [(Int n) (values (Int n) '())]
    [(Let x e body)
     (let ([temp-name (gensym 'tmp)])
       (values 
          temp-name 
          (list 
              temp-name 
              (rco-exp (Let x e body))
            )
        ))]
    [(Prim op es)
     (let ([temp-name (gensym 'tmp)])
       (values 
          temp-name
          (list
              temp-name 
              (rco-exp (Prim op es))
            )
        ))]
  ))

;; (rco-exp exp1) -> returns a monadic expression

(define (rco-exp exp1) 
  (match exp1
    [(Var x) (Var x)]
    [(Int n) (Int n)]
    [(Let x e body)
     (Let x (rco-exp e) (rco-exp body))]
    [(Prim op es)
      (let-values
         ([(atomic-front complex-back)
           (split-atomic (lambda (e) (not (atomic? e))) es)])
        (match complex-back
          ['() (Prim op es)]
          [(cons complex-first complex-rest)
            (let-values ([(atm-exp bindings) (rco-atom complex-first)])
              (let-values ([(temp-var temp-bound-expr) (values (car bindings) (cadr bindings))])
                (let ([new-es (append atomic-front (list (Var temp-var)) complex-rest)])
                  (Let atm-exp temp-bound-expr (rco-exp (Prim op new-es)))
                )))
          ]))
    ]))

;; remove-complex-opera* : Lvar -> Lvar^mon
(define (remove-complex-opera* p)
  (match p [(Program info e) (Program info (rco-exp e))]))

;----------------------------------------------------------------

;; explicate-control : Lvar^mon -> Cvar

(define (explicate_tail e)
  (match e
    [(Var x) (Return (Var x))]
    [(Int n) (Return (Int n))]
    [(Let x rhs body) (explicate_assign rhs x (explicate_tail body))]
    [(Prim op es) (Return (Prim op es))]
    [else (error 'explicate_tail "unexpected expression")]))

(define(explicate_assign e y cont)
  (match e
    [(Var x) (Seq (Assign (Var y) (Var x)) cont)]
    [(Int n) (Seq (Assign (Var y) (Int n)) cont)]
    [(Let x rhs body) (explicate_assign rhs x (explicate_assign body y cont))]
    [(Prim op es) (Seq (Assign (Var y) (Prim op es)) cont)]
    [else (error 'explicate_assign "unexpected expression")]))

(define (explicate-control p)
  (match p
    [(Program info e) (CProgram info (list (cons 'start (explicate_tail e))))]))

; explicate-control : Lvar^mon -> Cvar
; (define (explicate-control p)
;   (error "TODO: code goes here (explicate-control)"))

; ----------------------------------------------------------------


; ; select-instructions : Cvar -> x86var
; (define (select-instructions p)
;  (error "TODO: code goes here (select-instructions)"))
; all cases exactly from textbook pg 31
(define (atomic-optimization exp)
  (match exp
    [(Var x) (Var x)]
    [(Int i) (Imm i)]
    )
  )

(define (select-instructions-converter exp)
  (match exp
    [(Assign v exp)
     (match exp
       [(? atomic? exp) (list (Instr 'movq (list (atomic-optimization exp) v)))]
       [(Prim 'read '()) (list (Callq 'read_int 1) (Instr 'movq (list (Reg 'rax) v)))]
       [(Prim op (list v1 v2)) (let ([assembly_l1 (Instr 'movq (list (atomic-optimization v1) (Reg 'rax)))]
                                     [assembly_l2 (Instr (if (eq? op '+) 'addq 'subq) (list (atomic-optimization v2) (Reg 'rax)))]
                                     [assembly_l3 (Instr 'movq (list (Reg 'rax) v))])
                                  (list assembly_l1 assembly_l2 assembly_l3))]
       [(Prim '- (list v1)) (list (Instr 'movq (list (atomic-optimization v1) v))
                                  (Instr 'negq (list  v)))]
    )]
  )
)
(define (select-instructions-tail tail seq)
  (match tail
    [(Return exp) (append seq (select-instructions-converter (Assign (Reg 'rax) exp)) (list (Jmp 'conclusion)))]
    [(Seq rest tail) (select-instructions-tail tail (append seq (select-instructions-converter rest)))]
    )
  )
(define (select-instructions p)
  (match p
    [(CProgram info (list (cons label exp))) (X86Program info (list (cons label (Block '() (select-instructions-tail exp '())))))]
))


; ;----------------------------------------------------------------


;; assign-homes : x86var -> x86var
; (define (assign-homes p)
;   (error "TODO: code goes here (assign-homes)"))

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

(define (instr-update-homes env)
  (lambda (instr)
    (match instr
      [(Instr name args) (Instr name (map (lambda (var)
                                            (match var
                                              [(Var v) (Deref 'rbp (- (dict-ref env v)))]
                                              [_ var])) 
                                      args))]
      [_ instr])))

(define (assign-homes p)
  (match p
    [(X86Program info (list (cons label (Block '() instructions))))
     (let-values
        ([(env cnt) (generate-locations (dict-ref info 'locals-types) '() 0)])
        (X86Program (dict-set info 'stack-space cnt)
                    (list (cons label
                               (Block '()
                                      (map (lambda (ins) ((instr-update-homes env) ins)) instructions)
                                      )))))]
    )
)


; ;----------------------------------------------------------------


;; patch-instructions : x86var -> x86int
; (define (patch-instructions p)
;   (error "TODO: code goes here (patch-instructions)"))

(define (check-arg? argument)
  (match argument
    [(Deref reg off) #t]
    [(Imm n) (< 65536 n)]
    [_ #f]
  )
)

(define (patch-instruction instruction)
  ; (lambda (instruction)
    (match instruction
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
      [_ (list instruction)]
    ; )
  ))
(define (patch-instructions p)
  (match p
    [(X86Program info (list (cons label (Block '() instructions))))
      (let ([updated-instructions (map (lambda (ins) (patch-instruction ins)) instructions)])
        (X86Program info (list (cons label (Block '() (apply append updated-instructions)))))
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
  (let ([main-os 
          (match (system-type 'os)
              ['macos '_main]
              [_ 'main])])
    (list (cons main-os (Block '()
                     (list (Instr 'pushq (list (Reg 'rbp)))
                           (Instr 'movq (list (Reg 'rsp) (Reg 'rbp)))
                           (Instr 'subq (list (Imm (round-16 (dict-ref info 'stack-space))) (Reg 'rsp)))
                           (Jmp 'start)))))))

(define (generate-conclusion info)
  (list (cons
         'conclusion
         (Block '()
                (list (Instr 'addq (list (Imm (round-16 (dict-ref info 'stack-space))) (Reg 'rsp)))
                      (Instr 'popq (list (Reg 'rbp)))
                      (Retq))))))

;; prelude-and-conclusion : x86 -> x86
(define (prelude-and-conclusion p)
  (match p
    [(X86Program info blocks)
     (X86Program info (append (generate-prelude info)
                              blocks
                              (generate-conclusion info)))]))

; ;----------------------------------------------------------------

;; Define the compiler passes to be used by interp-tests and the grader
;; Note that your compiler file (the file that defines the passes)
;; must be named "compiler.rkt"
(define compiler-passes
  `(
     ;; Uncomment the following passes as you finish them.
     ("uniquify" ,uniquify ,interp-Lvar ,type-check-Lvar)
     ("remove complex opera*" ,remove-complex-opera* ,interp-Lvar ,type-check-Lvar)
     ("explicate control" ,explicate-control ,interp-Cvar ,type-check-Cvar)
     ("instruction selection" ,select-instructions ,interp-x86-0)
     ("assign homes" ,assign-homes ,interp-x86-0)
     ("patch instructions" ,patch-instructions ,interp-x86-0)
     ("prelude-and-conclusion" ,prelude-and-conclusion ,interp-x86-0)
     ))

;----------------------------------------------------------------

