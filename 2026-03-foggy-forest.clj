(defn axis-aligned [[ax ay] [bx by]]
  (and (= ay by) (< ax bx)))

(defn axis-any [[ax ay] [bx by]]
  (and (>= ay by) (< ax bx)))

(defn squares [xs pred]
  (for [src xs
        dst xs
        :when (pred src dst)
        :when (let [[ax ay] src [bx by] dst]
                (and (xs [(+ ax (- ay by)) (+ ay (- bx ax))])
                     (xs [(+ bx (- ay by)) (+ by (- bx ax))])))] 1))

(let [in (line-seq (java.io.BufferedReader. *in*))
      sz (count (first in))
      xf (keep-indexed
          (fn [idx val]
            (when (= val \#)
              [(mod idx sz) (quot idx sz)])))
      xs (into (hash-set) (comp cat xf) in)]
  (println "Part A:" (reduce + (squares xs axis-aligned)))
  (println "Part B:" (reduce + (squares xs axis-any))))
