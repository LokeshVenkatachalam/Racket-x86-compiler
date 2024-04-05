; Uniquify Test 5
(- 
  (+ 
    (let ([x 2]) (- x)) 
    (let ([x (read)]) x)
  ) 
  (let ([x 3]) x)
)