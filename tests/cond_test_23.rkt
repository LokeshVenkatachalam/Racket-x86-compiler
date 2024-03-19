; Excercise 4.5 Shrink Lif Test 2
(if (if (> (- 5 (- 3)) (- (- 3) (- 5)))
        (if 
            (let ([x #t]) (or x x))  
            (let ([x #t]) (not x)) 
            (and #t #f)
        )
        (if #f 
            (not #t) 
            (let ([x #t]) 
            (or x (not x)))
        )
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
                (- 4 x)
              )
         )
    )
)
; 42