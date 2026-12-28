(declare t1)

(defn t1 [q] (flat-map (list (fn [x] (cons  x ())) (list 1 2 3 4 5 6 7 8 9 10 ) )))

