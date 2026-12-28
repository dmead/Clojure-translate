(declare tzip listid squareall qs sort vecAdd singletons c1 cartesian)

(defn tzip [arg-1] (match-case tzip arg-1
    (() () ) ()
    ((cons   x  xs) (cons   y  ys) ) (cons  (list x y ) (tzip (list xs ys )))))

(defn listid [n] (flat-map (list (fn [x] (cons  x ())) n )))

(defn squareall [l] (flat-map (list (fn [x] (cons  (* x x) ())) l )))

(defn qs [arg-1] (match-case qs arg-1
    () ()
    (cons   h  t) (++ (qs (flat-map (list (fn [x] (if (<= x h) (cons  x ()) ())) t ))) (cons  h (qs (flat-map (list (fn [x] (if (> x h) (cons  x ()) ())) t )))))))

(defn sort [arg-1] (match-case sort arg-1
    () ()
    (cons   x  xs) (++ (sort (flat-map (list (fn [y] (if (< y x) (cons  y ()) ())) xs ))) (++ (list x ) (sort (flat-map (list (fn [y] (if (>= y x) (cons  y ()) ())) xs )))))))

(defn vecAdd [arg-1] (match-case vecAdd arg-1
    (xs ys ) (flat-map (list (fn [arg-1] (match-case lambda arg-1
    (x y ) (cons  (+ x y) ())
    _ ())) (tzip (list xs ys )) ))))

(defn singletons [xs] (flat-map (list (fn [arg-1] (match-case lambda arg-1
    (x ) (cons  x ())
    _ ())) xs )))

(defn c1 [_] (flat-map (list (fn [xs] (flat-map (list (fn [arg-1] (match-case lambda arg-1
    (3 x ) (cons  x ())
    _ ())) xs ))) (list (list (list 1 2 ) (list 3 4 ) ) (list (list 5 4 ) (list 3 2 ) ) ) )))

(defn cartesian [arg-1] (match-case cartesian arg-1
    (s1 s2 ) (flat-map (list (fn [x] (flat-map (list (fn [y] (cons  (list x y ) ())) s2 ))) s1 ))))

