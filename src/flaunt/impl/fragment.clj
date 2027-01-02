(ns flaunt.impl.fragment
  "URI fragment resolution within a registered resource."
  (:require [clojure.string :as str]
            [flaunt.impl.pointer :as pointer]))

(defn- unresolved-fragment-error
  [ref-str cause]
  (ex-info (str "Unable to resolve reference: " ref-str)
           {:type :unresolved-ref
            :ref ref-str}
           cause))

(defn resolve-fragment
  "Resolves `fragment` against `resource`, returning `{:node ... :path ...}`.

  The returned path is absolute from the containing document root."
  [resource fragment ref-str]
  (cond
    (or (nil? fragment) (= "" fragment))
    {:node (:node resource)
     :path (:path resource)}

    (str/starts-with? fragment "/")
    (try
      (let [{:keys [node path]} (pointer/locate-pointer (:node resource) fragment)]
        {:node node
         :path (into (:path resource) path)})
      (catch Exception e
        (throw (unresolved-fragment-error ref-str e))))

    :else
    (let [anchor (pointer/percent-decode fragment)
          entry (get-in resource [:anchors anchor])]
      (when-not entry
        (throw (unresolved-fragment-error ref-str nil)))
      {:node (:node entry)
       :path (:path entry)})))
