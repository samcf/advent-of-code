(defn solve [xs]
  (loop [len 1 step 0 idx 0 prev \?]
    (if (>= step len) len
        (if (>= idx (count xs))
          (recur len (inc step) (inc step) \?)
          (let [next (xs idx)]
            (if (and (= prev \?) (not= next \?))
              (recur len step idx next)
              (if (or (= prev \?) (= next \?) (= prev next))
                (recur len step (+ idx len) prev)
                (recur (inc len) 0 0 \?))))))))

(let [in (line-seq (java.io.BufferedReader. *in*))
      xs (into [] (map vec) in)]
  (println "Part A:" (time (transduce (map solve) + xs)))
  (println "Part B:" (time (solve (into [] cat xs)))))
