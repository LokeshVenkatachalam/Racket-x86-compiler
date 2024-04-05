; ; Excercise 4.4 Shrink Lif Test 1
; (let 
;  ([x 
;     (   let 
;         ([x (read)]) 
;         (   let 
;             ([y (read)]) 
;             (> x y)
;         )
;     )
;   ])
;   (if (not x) 0 1)
; )
; 42
(let ([a (if (or (and (>= 10 7) (<= 5 8)) (not (> 3 4))) 6 (- 0 6))])
    (let ([b (if (and (> a 0) (or (<= a 10) (>= a 20))) (+ a 4) (- a 4))])
      (if (>= (+ a b) 15)
          (let ([c (- a b)])
            (if (or (and (< c (- 0 5)) (>= c (- 0 10))) (and (> c 5) (<= c 10)))
                (let ([d (+ c 12)])
                  (- d 7))
                (let ([e (- c 12)])
                  (+ e 17))))
          (let ([f (+ a b)])
            (if (and (<= f 5) (> f (- 0 5)))
                (let ([g (+ f 32)])
                  (- g 8))
                (let ([h (- f 18)])
                  (+ h 18)))))))
; 42