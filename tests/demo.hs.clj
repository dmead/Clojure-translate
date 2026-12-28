(declare add add1 mysum mymap mymap1 cart)

(defn add [arg-1] (match-case add arg-1
    (x y ) (+ x y)))

(defn add1 [x] (fn [y] (+ x y)))

(defn mysum [arg-1] (match-case mysum arg-1
    () 0
    (cons   x  xs) (+ x (mysum xs))))

(defn mymap [arg-1] (fn [arg-2] (match-case mymap (list arg-1 arg-2)
    (f () ) ()
    (f (cons   x  xs) ) (cons  (f x) ((mymap f) xs)))))

(defn mymap1 [arg-1] (match-case mymap1 arg-1
    (f () ) ()
    (f (cons   x  xs) ) (cons  (f x) (mymap1 (list f xs )))))

(defn cart [xs] (fn [ys] (flat-map (list (fn [x] (flat-map (list (fn [y] (cons  (list x y ) ())) ys ))) xs ))))

