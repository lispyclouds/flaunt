(ns flaunt.impl.reference
  "Reference string parsing and target resolution."
  (:require [clojure.string :as str]
            [flaunt.impl.fragment :as fragment]
            [flaunt.impl.loader :as loader]
            [flaunt.impl.location :as location]))

(defn split-ref
  "Splits a `$ref` string into `[document-part fragment]`."
  [ref-str]
  (let [parts (str/split ref-str #"#" 2)]
    (if (= 1 (count parts))
      [(first parts) nil]
      [(first parts) (second parts)])))

(defn ref-node?
  [node]
  (and (map? node)
       (contains? node "$ref")))

(defn resolve-ref-target
  "Resolves a reference node to its target location and value."
  [ctx node]
  (let [ref-str (get node "$ref")]
    (when-not (string? ref-str)
      (throw (ex-info (str "Invalid $ref value: " (pr-str ref-str))
                      {:type :invalid-ref
                       :ref ref-str})))
    (let [[doc-part fragment-part] (split-ref ref-str)
          target-location (location/resolve-doc-location (:location ctx) doc-part)
          target-doc (loader/load-document target-location (:doc-cache ctx))
          target-node (fragment/resolve-fragment target-doc fragment-part ref-str)]
      {:ref ref-str
       :location target-location
       :fragment fragment-part
       :node target-node
       :id [target-location fragment-part]})))
