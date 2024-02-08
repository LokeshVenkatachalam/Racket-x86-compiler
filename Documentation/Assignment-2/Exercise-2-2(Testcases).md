# Exercises 2.2:

Create five `LVar` programs that exercise the most interesting parts of the `uniquify` pass; that is, the programs should include **let forms**, **variables**,and **variables that shadow each other**.

The five programs should be placed in the subdirectory named `tests`, and the file names should start with `var_test_` followed by a unique integer and end with the file extension `.rkt`.

The `run-tests.rkt` script in the support code checks whether the output programs produce the same result
as the input programs.

The script uses the `interp-tests` function (appendix A.2) from `utilities.rkt` to test your `uniquify` pass on the example programs. The passes parameter of `interp-tests` is a list that should have one entry for each pass in your compiler.

For now, define passes to contain just one entry for `uniquify` as follows:

```racket
(define passes
(list (list "uniquify" uniquify interp_Lvar type-check-Lvar)))
```

Run the `run-tests.rkt` script in the support code to check whether the outputprograms produce the same result as the input programs.

## Test cases:

### Test 1:

```racket
42
```

### Uniquify Output 1:

```racket
(Program '() (Int 42))
```

### Test 2:

```racket
(+ 20 22)
```

### Uniquify Output 2:

```racket
(Program '() (Prim '+ (list (Int 20) (Int 22))))
```

### Test 3:

```racket
(let ([x 41]) (+ x 1))
```

### Uniquify Output 3:

```racket
(Program '()
    (Let
     'x14288
     (Int 41)
     (Prim '+ (list (Var 'x14288) (Int 1)
    ))))
```

### Test 4:

```racket
(let ([x 1])
    (+ (let ([x 2]) x) x))
```

### Uniquify Output 4:

```racket
(Program
 '()
 (  Let
    'x14289
    (Int 1)
    (Prim '+
        (list
            (Let 'x14290 (Int 2) (Var 'x14290))
            (Var 'x14289)
        )
    )
))
```

### Test 5:

```racket
(let ([x 1])
    (let ([y (+ x x)])
        (let ([x (+ y y)]) (+ x y))))
```

### Uniquify Output 5:

```racket
(Program
 '()
 (Let
  'x14291
  (Int 1)
  (Let
   'y14292
   (Prim '+ (list (Var 'x14291) (Var 'x14291)))
   (Let
    'x14293
    (Prim '+ (list (Var 'y14292) (Var 'y14292)))
    (Prim '+ (list (Var 'x14293) (Var 'y14292)))))))
```

### Test 6:

```racket
(let ([x 1])
    (let ([y (+ x x)])
        (let ([x (+ x x)]) (+ x y))))
```

### Uniquify Output 6:

```racket
(Program
 '()
 (Let
  'x14294
  (Int 1)
  (Let
   'y14295
   (Prim '+ (list (Var 'x14294) (Var 'x14294)))
   (Let
    'x14296
    (Prim '+ (list (Var 'x14294) (Var 'x14294)))
    (Prim '+ (list (Var 'x14296) (Var 'y14295)))))))
```

### Test 7:

```racket
(let ([x 1])
  (let ([y x])
    (let ([x (+ x x)])
      (let
        ([y (let ([x (+ x x)]) (+ x x))])
        (+ y x)
      ))))
```

### Uniquify Output 7:

```racket
(Program
 '()
 (Let
  'x14297
  (Int 1)
  (Let
   'y14298
   (Var 'x14297)
   (Let
    'x14299
    (Prim '+ (list (Var 'x14297) (Var 'x14297)))
    (Let
     'y14300
     (Let
      'x14301
      (Prim '+ (list (Var 'x14299) (Var 'x14299)))
      (Prim '+ (list (Var 'x14301) (Var 'x14301))))
     (Prim '+ (list (Var 'y14300) (Var 'x14299))))))))
```

### Test 8:

```racket
(-
  (+
    (let ([x 2]) (- x))
    (let ([x (read)]) x)
  )
  (let ([x 3]) x)
)
```

### Uniquify Output 8:

```racket
(Program
 '()
 (Prim
  '-
  (list
   (Prim
    '+
    (list
     (Let 'x14302 (Int 2) (Prim '- (list (Var 'x14302))))
     (Let 'x14303 (Prim 'read '()) (Var 'x14303))))
   (Let 'x14304 (Int 3) (Var 'x14304)))))
```
