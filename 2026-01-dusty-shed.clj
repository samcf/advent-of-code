(let [in (line-seq (java.io.BufferedReader. *in*))
      xs (sequence (map parse-long) in)
      ys (sort-by val (frequencies xs))]
  (println "Part A:" (transduce (map key) * (take-last 3 ys)))
  (println "Part B:" (transduce (map key) * (take      3 ys))))
