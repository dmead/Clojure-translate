(declare filtergte filterLT quicksort mytake fib nth)

(defn filtergte [arg-1] (match-case filtergte arg-1
    (q () ) ()
    (q (cons   x  xs) ) (if (<= q x) (cons  x (filtergte (list q xs ))) (filtergte (list q xs )))))

(defn filterLT [arg-1] (match-case filterLT arg-1
    (q () ) ()
    (q (cons   x  xs) ) (if (> q x) (++ (list x ) (filterLT (list q xs ))) (filterLT (list q xs )))))

(defn quicksort [arg-1] (match-case quicksort arg-1
    () ()
    (cons   x  xs) (++ (quicksort (filterLT (list x xs ))) (++ (list x ) (quicksort (filtergte (list x xs )))))))

(defn mytake [arg-1] (match-case mytake arg-1
    (0 _ ) ()
    (n (cons   x  xs) ) (cons  x (mytake (list (- n 1) xs )))))

(defn fib [arg-1] (match-case fib arg-1
    0 0
    1 1
    n (+ (fib (- n 1)) (fib (- n 2)))))

(defn nth [arg-1] (match-case nth arg-1
    (0 (cons   x  xs) ) x
    (n (cons   x  xs) ) (nth (list (- n 1) xs ))))

