; Excercise 4.4 Shrink Lif Test 2
(if (if (> (- 5 (- 3)) (- (- 3) (- 5)))
        (if #t (not #f) (and #t #f))
        (if #f (not #t) (or #t #f))
    )
    (let ([x (+ (- 4) (- 5))])
         (let ([y (+ x (- x (- x)))])
              ( + 
                (   + 
                    x 
                    (let ([z (+ 10 (- 5))]) (+ 5 z))
                )   
                (- 3 x)
              )
         )
    )
    (let ([x (+ (- 4) (- 5))])
         (let ([y (+ x (- x (- x)))])
              ( + 
                (   + 
                    x 
                    (let ([z (+ 10 (- 5))]) (+ 5 z))
                )   
                (- x 4)
              )
         )
    )
)
; 42