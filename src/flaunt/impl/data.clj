(ns flaunt.impl.data
  "Plain Clojure data normalization for parsed documents.")

(defn normalize-data
  "Converts parser output into plain Clojure data (maps, vectors, sets)."
  [data]
  (cond
    (map? data)
    (reduce-kv (fn [acc k v]
                 (assoc acc (normalize-data k) (normalize-data v)))
               {}
               data)

    (sequential? data)
    (into [] (map normalize-data) data)

    (set? data)
    (into #{} (map normalize-data) data)

    :else data))
