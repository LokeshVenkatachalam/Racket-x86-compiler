;Remove Complex Commands Test 3
(let ([x (+ (- 4) (- 5))])
    (let ([y (+ x (- x (- x)))])
        (+ 
            (+ 
                x 
                (let ([z (+ 10 (read))]) (+ 5 z))
            ) 
            (- x 5))
        ))