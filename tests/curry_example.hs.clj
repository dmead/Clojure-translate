(declare add3)

(defn add3 [x] (fn [y] (fn [z] (+ (+ x y) z))))

