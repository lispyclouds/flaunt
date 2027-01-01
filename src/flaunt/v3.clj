(ns flaunt.v3
  "OpenAPI 3+ parser with full reference resolution."
  (:require [flaunt.impl :as impl]))

(defn parse
  "Parses an OpenAPI document from a YAML/JSON string or input stream and
  returns a fully resolved, inlined Clojure map.

  Circular references throw an ExceptionInfo with `:type :circular-ref`."
  [source]
  (impl/parse source))
