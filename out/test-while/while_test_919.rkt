; Excercise 4.2 Shrink Lif Test 5

; (<= e1 e2)  =>   (not (< e2 e1))  iswrong!

;  When compiling 
;  , one must always keep in mind that expressions may contain side effects
;  , such as (read).
;  Flipping the order of e1 and e2 can change a program’s behavior
;  , which means that the above transformation is incorrect.
(let ([a (read)])
  (if (and (> a (read)) (<= a (read)))
      (+ a 20)
      (if (or (< a 10) (> a 40)) (- a 10) (+ a 10))))