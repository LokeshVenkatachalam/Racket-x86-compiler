; Uniquify Test 6
(let ([x 1]) 
    (let ([y (+ x x)]) 
        (let ([x (+ x x)]) (+ x y))))
