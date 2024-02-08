; Uniquify Test 2
(let ([x 1]) 
    (let ([y (+ x x)]) 
        (let ([x (+ y y)]) (+ x y))))
