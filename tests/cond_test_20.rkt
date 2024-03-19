; Excercise 4.4 Shrink Lif Test 1
(let 
 ([x 
    (   let 
        ([x (read)]) 
        (   let 
            ([y (read)]) 
            (> x y)
        )
    )
  ])
  (if (not x) 0 1)
)
