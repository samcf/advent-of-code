(require '[clojure.string :as s])

(defn parse [s]
  (condp re-find s
    #"\[(\d)\]"       :>> (fn [[_ x]] [:app (parse-long x)])
    #"\[(\d)\]"       :>> (fn [[_ x]] [:app (parse-long x)])
    #"\[\*(\d)\]"     :>> (fn [[_ x]] [:mul (parse-long x)])
    #"\[\/(\d)\]"     :>> (fn [[_ x]] [:div (parse-long x)])
    #"\[(\d)->(\d)\]" :>> (fn [[_ x y]] [:rep (parse-long x) (parse-long y)])
    #"\[oct\]"        :>> (fn [_] [:oct])
    #"\[bksp\]"       :>> (fn [_] [:bck])))

(defn change [x [o a b]]
  (case o
    :app (if (> x 0) (+ (* x 10) a) a)
    :mul (* x a)
    :div (quot x a)
    :rep (parse-long (s/replace (str x) (str a) (str b)))
    :oct (parse-long (format "%o" x))
    :bck (if (> x 9) (quot x 10) 0)))

(defn valid [x]
  (keep
   (fn [o]
     (let [y (change x o)]
       (when (and (<= y 9999) (not= x y))
         [x o])))))

(defn solve [x depth xs]
  (if (zero? depth)
    (list x)
    (into
     (hash-set)
     (mapcat
      (fn [o]
        (solve
         (change x o)
         (dec depth) xs))) xs)))

(defn solve' [x xs]
  (loop [next (into clojure.lang.PersistentQueue/EMPTY (valid x) xs)
         vstd (hash-set)]
    (if-let [[x o] (peek next)]
      (if (vstd [x o])
        (recur (pop next) vstd)
        (recur (into (pop next) (valid (change x o)) xs)
               (conj vstd [x o])))
      (map first vstd))))

(let [in (first (line-seq (java.io.BufferedReader. *in*)))
      xs (map parse (s/split in #" "))]
  (println "Part A:" (reduce + (solve 0 3 xs)))
  (println "Part B:" (transduce (distinct) + (solve' 0 xs))))
