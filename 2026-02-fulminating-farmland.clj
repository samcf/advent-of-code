(def idx {\r 0 \o 1 \y 2 \g 3 \b 4 \v 5})
(def rvr {\r 0 \v 1 \b 2 \g 3 \y 4 \o 5})

(defn step [[a b]]
  (let [i (idx a) j (idx b)]
    (cond
      (= a b) 6
      (< i j) (- j i)
      (> i j) (+ (- 6 i) j))))

(defn distance [xs]
  (transduce (map step) + (partition 2 1 (into [\r] xs))))

(let [xs (first (line-seq (java.io.BufferedReader. *in*)))]
  (println "Part A:" (distance xs))
  (println "Part B:" (distance (sort-by rvr xs))))
