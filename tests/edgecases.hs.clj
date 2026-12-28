(declare later helper isEven isOdd sign vowel pick ones cons_ third member zipw adder swapper two shadow pairs nested heads firstOf deep ident)

(defn later [x] (+ (helper x) 1))

(defn helper [x] (* x 10))

(defn isEven [arg-1] (match-case isEven arg-1
    0 1
    n (isOdd (- n 1))))

(defn isOdd [arg-1] (match-case isOdd arg-1
    0 0
    n (isEven (- n 1))))

(defn sign [arg-1] (match-case sign arg-1
    -1 100
    0 0
    n n))

(defn vowel [arg-1] (match-case vowel arg-1
    \a 1
    \space 2
    c 0))

(defn pick [a] (fn [b] (fn [c] (if (> a b) b c))))

(defn ones [list_] (flat-map (list (fn [fn_] (if (> fn_ 1) (cons  fn_ ()) ())) list_ )))

(defn cons_ [params] (fn [b0] (- params b0)))

(defn third [arg-1] (match-case third arg-1
    (a b c ) c))

(defn member [arg-1] (fn [arg-2] (match-case member (list arg-1 arg-2)
    (x () ) 0
    (x (cons   y  ys) ) (if (<= x y) y ((member x) ys)))))

(defn zipw [arg-1] (fn [arg-2] (fn [arg-3] (match-case zipw (list arg-1 arg-2 arg-3)
    (f () ys ) ()
    (f xs () ) ()
    (f (cons   x  xs) (cons   y  ys) ) (cons  ((f x) y) (((zipw f) xs) ys))))))

(defn adder [n] (fn [x] (fn [y] (+ x (* y n)))))

(defn swapper [p] ((fn [arg-1] (match-case lambda arg-1
    (a b ) (list b a ))) p))

(defn two [x] (((fn [a] (fn [b] (- a b))) x) 3))

(defn shadow [x] ((fn [x] (+ x 1)) (* x 2)))

(defn pairs [n] (flat-map (list (fn [x] (flat-map (list (fn [y] (if (< x y) (cons  (list x y ) ()) ())) n ))) n )))

(defn nested [xss] (flat-map (list (fn [xs] (cons  (flat-map (list (fn [y] (cons  (+ y 1) ())) xs )) ())) xss )))

(defn heads [xss] (flat-map (list (fn [arg-1] (match-case lambda arg-1
    (cons   x  rest) (cons  x ())
    _ ())) xss )))

(defn firstOf [arg-1] (match-case firstOf arg-1
    (cons   x  _) x))

(defn deep [arg-1] (match-case deep arg-1
    (cons   (a b )  (cons   (c d )  rest)) (list (+ a d) (+ b c) rest )))

(defn ident [xs] xs)

