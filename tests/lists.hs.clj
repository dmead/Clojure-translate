(declare trav)

(defn trav [arg-1] (match-case trav arg-1
    () ()
    (cons   x  xs) (cons  x (trav xs))))

