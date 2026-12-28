(declare add addtuple)

(defn add [x] (fn [y] (+ x y)))

(defn addtuple [arg-1] (match-case addtuple arg-1
    (x y ) (+ x y)))

