(ns flaunt.impl.reference
  "Reference string parsing and target resolution."
  (:require [clojure.string :as str]
            [flaunt.impl.fragment :as fragment]
            [flaunt.impl.loader :as loader]
            [flaunt.impl.location :as location]))

(defn split-ref
  "Splits a `$ref` string into `[document-part fragment]`."
  [ref-str]
  (let [[p1 p2] (str/split ref-str #"#" 2)]
    [p1 p2]))

(defn ref-node?
  [node]
  (and (map? node) (contains? node "$ref")))

(defn resolve-ref-target
  "Resolves a reference node to its target location and value."
  [ctx node]
  (let [ref-str (get node "$ref")]
    (when-not (string? ref-str)
      (throw (ex-info (str "Invalid $ref value: " (pr-str ref-str))
                      {:type :invalid-ref
                       :ref ref-str})))
    (let [[doc-part fragment-part] (split-ref ref-str)
          base-location (:location ctx)
          target-location (location/resolve-doc-location base-location doc-part)]
      (when-not (location/allowed-target? base-location target-location)
        (throw (ex-info (str "HTTP(S) documents may only reference HTTP(S) locations: " ref-str)
                        {:type :disallowed-ref
                         :ref ref-str
                         :base-location base-location
                         :target-location target-location})))
      (let [target-doc (loader/load-document target-location (:doc-cache ctx))
            target-node (fragment/resolve-fragment target-doc fragment-part ref-str)]
        {:ref ref-str
         :location target-location
         :fragment fragment-part
         :node target-node
         :id [target-location fragment-part]}))))
