; Excercise 4.2 Shrink Lif Test 2
(let ([a (read)])
  (if (and (> a 25) (<= a 35))
      (+ a 20)
      (if (or (< a 10) (> a 40)) (- a 10) (+ a 10))))