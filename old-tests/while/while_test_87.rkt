; Uniquify Test 4
(let ([x 1]) 
    (let ([y x]) 
        (let ([x (+ x x)]) 
            (let 
                ([y (let ([x (+ x x)]) (+ x x))])
                (+ y x)
            ))))
