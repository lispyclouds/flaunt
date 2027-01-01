(ns flaunt.test-helpers
  (:require [clj-yaml.core :as yaml]
            [flaunt.v3 :as v3]))

(defn parse-map
  [spec]
  (v3/parse (yaml/generate-string spec)))

(defn contains-ref?
  [x]
  (cond
    (map? x) (or (contains? x "$ref")
                 (some contains-ref? (vals x)))
    (sequential? x) (some contains-ref? x)
    (set? x) (some contains-ref? x)
    :else false))
