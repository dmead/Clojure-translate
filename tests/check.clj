;; Loads each translated test program and checks its answers against the ones
;; GHC gives for the Haskell original. From the top of the repository, after
;; translating the tests:
;;
;;   clojure tests/check.clj
;;
;; Names here have a dash so that no translated program can redefine them.

(load-file "backend.clj")

(def bad-count (atom 0))

(defn run-checks [file checks]
  (load-file (str "tests/" file ".hs.clj"))
  (doseq [[expr expected] (partition 2 checks)]
    (let [actual (try (eval expr) (catch Throwable e e))]
      (when-not (= expected actual)
        (swap! bad-count inc)
        (println file expr "\n  expected" expected "\n  got     " actual)))))

(run-checks "tupleadd" '[
  (add '(2 3))  5
])

(run-checks "simpleadd" '[
  ((add 2) 3)  5
])

(run-checks "lists" '[
  (trav '(1 2 3))  (1 2 3)
  (trav '((1) (2 3)))  ((1) (2 3))
])

(run-checks "map" '[
  (add1 4)  5
  (mymap (list add1 '(1 2 3)))  (2 3 4)
])

(run-checks "hanoi" '[
  (hanoi 0)  ()
  (hanoi 3)  ((1 3) (1 2) (3 2) (1 3) (2 1) (2 3) (1 3))
  (count (hanoi 6))  63
])

(run-checks "add" '[
  ((add 2) 3)  5
  (addtuple '(2 3))  5
])

(run-checks "curry_example" '[
  (((add3 1) 2) 3)  6
])

(run-checks "lambda" '[
  ((add 2) 3)  5
])

(run-checks "compSimple" '[
  (t1 0)  (1 2 3 4 5 6 7 8 9 10)
])

(run-checks "myflip" '[
  (myflip '(1 2 3 4 5))  (2 1 4 3 5)
  (myflip '(7))  (7)
])

(run-checks "demo" '[
  (add '(2 3))  5
  ((add1 2) 3)  5
  (mysum '(1 2 3))  6
  ((mymap (add1 5)) '(1 2))  (6 7)
  ((mymap mysum) '((1 2) (3 4)))  (3 7)
  (mymap1 (list mysum '((1 2) (3 4))))  (3 7)
  ((cart '(1 2)) '(3 4))  ((1 3) (1 4) (2 3) (2 4))
])

(run-checks "quicksort" '[
  (quicksort '(3 1 2 5 4 3))  (1 2 3 3 4 5)
  (mytake '(2 (7 8 9)))  (7 8)
  (fib 15)  610
  (nth '(1 (7 8 9)))  8
  (filtergte '(2 (1 2 3)))  (2 3)
  (filterLT '(2 (1 2 3)))  (1)
])

(run-checks "comprehensions" '[
  (tzip '((1 2) (3 4)))  ((1 3) (2 4))
  (listid '(1 2))  (1 2)
  (squareall '(1 2 3))  (1 4 9)
  (qs '(3 1 2 3))  (1 2 3 3)
  (sort '(3 1 2 3))  (1 2 3 3)
  (vecAdd '((1 2) (10 20)))  (11 22)
  (singletons '((1) (2 3) () (4)))  (1 4)
  (c1 0)  (4 2)
  (cartesian '((1 2) (3 4)))  ((1 3) (1 4) (2 3) (2 4))
])

(run-checks "edgecases" '[
  (later 4)  41
  (isEven 7)  0
  (list (sign -1) (sign 0) (sign 5))  (100 0 5)
  (list (vowel \a) (vowel \space) (vowel \b))  (1 2 0)
  (list (((pick 3) 2) 1) (((pick 1) 2) 9))  (2 9)
  (ones '(1 2 3))  (2 3)
  ((cons_ 9) 4)  5
  (third '(1 2 3))  3
  ((member 3) '(1 2 5))  5
  (((zipw (fn [a] (fn [b] (* a b)))) '(1 2 3)) '(4 5))  (4 10)
  (((adder 3) 1) 2)  7
  (swapper '(1 2))  (2 1)
  (two 10)  7
  (shadow 5)  11
  (pairs '(1 2 3))  ((1 2) (1 3) (2 3))
  (nested '((1 2) () (3)))  ((2 3) () (4))
  (heads '((1 2) () (3)))  (1 3)
  (firstOf '(4 5))  4
  (deep '((1 2) (3 4) (5 6)))  (5 5 ((5 6)))
  (ident '((1) (2)))  ((1) (2))
])

(println (if (zero? @bad-count) "all translated programs agree with GHC" (str @bad-count " wrong")))
(System/exit (if (zero? @bad-count) 0 1))
