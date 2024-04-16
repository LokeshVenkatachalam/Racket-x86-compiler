(let ([x 0])
 (let ([y 10])
    (let ([result 0])
        (begin
            (while (<= x y)
                (begin
                    (set! result (+ result x))
                    (set! x (+ x 1))
                )
            )
            result
        )
    )))