#lang racket
(require racket/set racket/stream)
(require racket/fixnum)
(require "interp-Lint.rkt")
(require "interp-Lvar.rkt")
(require "interp-Cvar.rkt")
(require "type-check-Lvar.rkt")
(require "type-check-Cvar.rkt")
(require "utilities.rkt")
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

(define (split-where pred lst)
  (match lst
    ['() (values '() '())]
    ;; If the list is not empty, destructure it into head (a) and tail (d).
    [(cons a d)
     (if (pred a)
         (values '() lst)
         (let-values ([(before-split after-split) (split-where pred d)])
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
           (split-where (lambda (e) (not (atomic? e))) es)])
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




  ;    (let ([output 
  ;           (map (lambda (operand) 
  ;             (let-values (((atom_exp map_list) (rco_atom operand)))
  ;               (values atom_exp map_list)))
  ;             es)
  ;           ])
  ;       (let ([out-es (map (lambda (lst_elem) (car lst_elem)) output)])
  ;         (let ([out-map (map (lambda (lst_elem) (cadr lst_elem)) output)])

  ;       )))
    
  ;           ])
  ;         )
          
  ;      (values 
  ;         temp-name
  ;         (list (list
  ;             temp-name 
  ;             (rco_exp (Prim op es))
  ;           ))
  ;       ))]
  ; ))

;; (rco-at exp1) -> returns a 2 values 
;;               ->(<atm exp> <List of pair (<temp_var>,<mapped exp>) >)

;; remove-complex-opera* : Lvar -> Lvar^mon
(define (remove-complex-opera* p)
  (match p [(Program info e) (Program info (rco-exp e))]))
; (define (remove-complex-opera* p)
;   (error "TODO: code goes here (remove-complex-opera*)"))

;----------------------------------------------------------------

;; explicate-control : Lvar^mon -> Cvar

;; explicate-control : Lvar^mon -> Cvar
(define (explicate-control p)
  (error "TODO: code goes here (explicate-control)"))

;----------------------------------------------------------------


;; select-instructions : Cvar -> x86var
(define (select-instructions p)
  (error "TODO: code goes here (select-instructions)"))

;; assign-homes : x86var -> x86var
(define (assign-homes p)
  (error "TODO: code goes here (assign-homes)"))

;; patch-instructions : x86var -> x86int
(define (patch-instructions p)
  (error "TODO: code goes here (patch-instructions)"))

;; prelude-and-conclusion : x86int -> x86int
(define (prelude-and-conclusion p)
  (error "TODO: code goes here (prelude-and-conclusion)"))

;----------------------------------------------------------------


;; Define the compiler passes to be used by interp-tests and the grader
;; Note that your compiler file (the file that defines the passes)
;; must be named "compiler.rkt"
(define compiler-passes
  `(
     ;; Uncomment the following passes as you finish them.
     ("uniquify" ,uniquify ,interp-Lvar ,type-check-Lvar)
     ("remove complex opera*" ,remove-complex-opera* ,interp-Lvar ,type-check-Lvar)
     ;; ("explicate control" ,explicate-control ,interp-Cvar ,type-check-Cvar)
     ;; ("instruction selection" ,select-instructions ,interp-x86-0)
     ;; ("assign homes" ,assign-homes ,interp-x86-0)
     ;; ("patch instructions" ,patch-instructions ,interp-x86-0)
     ;; ("prelude-and-conclusion" ,prelude-and-conclusion ,interp-x86-0)
     ))

;----------------------------------------------------------------
