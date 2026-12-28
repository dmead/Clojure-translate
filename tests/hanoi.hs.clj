(declare dohanoi hanoi)

(defn dohanoi [arg-1] (match-case dohanoi arg-1
    (0 _ _ _ ) ()
    (n from to using ) (++ (dohanoi (list (- n 1) from using to )) (++ (list (list from to ) ) (dohanoi (list (- n 1) using to from ))))))

(defn hanoi [n] (dohanoi (list n 1 3 2 )))

