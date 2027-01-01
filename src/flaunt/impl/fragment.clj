(ns flaunt.impl.fragment
  "URI fragment and anchor resolution."
  (:require [clojure.string :as str]
            [flaunt.impl.pointer :as pointer]))

(defn find-anchor
  "Finds a JSON Schema `$anchor` (or plain-name `$id` fragment) in `node`."
  [node anchor]
  (cond
    (map? node)
    (let [node-anchor (or (get node :$anchor) (get node "$anchor"))
          node-id (or (get node :$id) (get node "$id"))]
      (if (or (= anchor node-anchor)
              (and (string? node-id)
                   (str/ends-with? node-id (str "#" anchor))))
        node
        (some #(find-anchor % anchor) (vals node))))

    (sequential? node)
    (some #(find-anchor % anchor) node)

    :else nil))

(defn resolve-fragment
  "Resolves a URI fragment against a document."
  [doc fragment ref-str]
  (cond
    (or (nil? fragment) (= "" fragment)) doc
    (str/starts-with? fragment "/") (try
                                      (pointer/get-pointer doc fragment)
                                      (catch Exception e
                                        (throw (ex-info (str "Unable to resolve reference: " ref-str)
                                                        {:type :unresolved-ref
                                                         :ref ref-str}
                                                        e))))
    :else
    (let [anchor (pointer/percent-decode fragment)
          target (find-anchor doc anchor)]
      (when-not target
        (throw (ex-info (str "Unable to resolve reference: " ref-str)
                        {:type :unresolved-ref
                         :ref ref-str})))
      target)))
