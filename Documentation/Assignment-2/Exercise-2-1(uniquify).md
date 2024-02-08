# Exercise 2.1:

Complete the `uniquify` pass by filling in the blanks in figure 2.14; that
is, implement the cases for variables and for the `let` form in the file `compiler.rkt` in the support code.

```racket
(define (uniquify_exp env)
   (lambda (e)
      (match e
         [(Var x) ___]
         [(Int n) (Int n)]
         [(Let x e body) ___]
         [(Prim op es)
            (Prim op (for/list ([e es]) ((uniquify_exp env) e)))])))
(define (uniquify p)
   (match p
      [(Program '() e) (Program '() ((uniquify_exp '()) e))]))
```

## Solution:

## Code:

```racket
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
```
