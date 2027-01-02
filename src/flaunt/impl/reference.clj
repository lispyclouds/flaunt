(ns flaunt.impl.reference
  "Reference string parsing and target resolution."
  (:require [flaunt.impl.location :as location]
            [flaunt.impl.registry :as registry]))

(defn split-ref
  "Splits a `$ref` string into `[document-part fragment]`."
  [ref-str]
  (location/split-fragment ref-str))

(defn ref-node?
  [node]
  (and (map? node) (contains? node "$ref")))

(defn resolve-ref-target
  "Resolves a reference node to its target location and value."
  [ctx node mode]
  (let [ref-str (get node "$ref")]
    (when-not (string? ref-str)
      (throw (ex-info (str "Invalid $ref value: " (pr-str ref-str))
                      {:type :invalid-ref
                       :ref ref-str})))
    (let [[doc-part fragment-part] (split-ref ref-str)
          base-location (:base-uri ctx)
          target-location (location/resolve-doc-location base-location doc-part)]
      (when-not (location/allowed-target? base-location target-location)
        (throw (ex-info (str "HTTP(S) documents may only reference HTTP(S) locations: " ref-str)
                        {:type :disallowed-ref
                         :ref ref-str
                         :base-location base-location
                         :target-location target-location})))
      (let [target-resource (registry/load-document-resource! (:registry ctx)
                                                              target-location
                                                              mode
                                                              (:doc-cache ctx))
            {:keys [node path resource]}
            (registry/resolve-target (:registry ctx) target-resource fragment-part ref-str)]
        {:ref ref-str
         :base-uri (:base-uri resource)
         :location target-location
         :fragment fragment-part
         :node node
         :id [(:document-id resource) path]}))))
