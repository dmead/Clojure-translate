(declare myflip)

(defn myflip [arg-1] (match-case myflip arg-1
    () ()
    (x ) (list x )
    (cons   x  (cons   y  xs)) (cons  y (cons  x (myflip xs)))))

