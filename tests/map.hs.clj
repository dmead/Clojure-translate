(declare add1 mymap)

(defn add1 [x] (+ x 1))

(defn mymap [arg-1] (match-case mymap arg-1
    (f () ) ()
    (f (cons   x  xs) ) (cons  (f x) (mymap (list f xs )))))

