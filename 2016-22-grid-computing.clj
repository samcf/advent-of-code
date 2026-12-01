(require '[clojure.math.combinatorics :as c])

(defn pairs [xs]
  (loop [xs (c/combinations xs 2) rs #{}]
    (if (seq xs)
      (let [[[ax ay as au] [bx by bs bu]] (first xs)]
        (if (or (and (pos? au) (<= au (- bs bu)))
                (and (pos? bu) (<= bu (- as au))))
          (recur (rest xs) (conj rs [ax ay bx by]))
          (recur (rest xs) rs)))
      (count rs))))

(let [in (line-seq (java.io.BufferedReader. *in*))
      xf (comp (map (fn [ln] (re-seq #"\d+" ln)))
               (map (fn [xs] (take 4 xs)))
               (map (fn [xs] (into [] (map parse-long) xs))))
      xs (into [] xf (drop 2 in))]
  (println "Part A:" (pairs xs))
  (println "Part B:" 1))
