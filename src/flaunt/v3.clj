(ns flaunt.v3
  "OpenAPI 3+ parser with full reference resolution."
  (:require [flaunt.impl :as impl]))

(defn parse
  "Parses an OpenAPI document from a YAML/JSON string or input stream and
  returns a fully resolved, inlined Clojure map.

  Optionally accepts a `base-uri` (string or `java.net.URI`) used as the
  document's retrieval URI for resolving relative references. The base URI is
  only used for resolution and is not loaded.

  Circular references throw an ExceptionInfo with `:type :circular-ref`."
  ([source]
   (impl/parse source))
  ([source base-uri]
   (impl/parse source base-uri)))
