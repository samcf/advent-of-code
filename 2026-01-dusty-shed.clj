(let [in (line-seq (java.io.BufferedReader. *in*))
      xs (sort-by val (frequencies (map parse-long in)))]
  (println "Part A:" (transduce (map key) * (take 3 (reverse xs))))
  (println "Part B:" (transduce (map key) * (take 3 xs))))
