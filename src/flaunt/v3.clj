(ns flaunt.v3
  "OpenAPI 3+ parser with full reference resolution."
  (:require [flaunt.impl.document :as document]
            [flaunt.impl.location :as location]
            [flaunt.impl.resolver :as resolver]))

(defn parse
  "Parses an OpenAPI document from a YAML/JSON string or input stream and returns a fully resolved, inlined Clojure map.

  Optionally accepts a `base-uri` (string or `java.net.URI`) used as the document's retrieval URI for resolving relative references."
  ([source]
   (resolver/resolve-document (document/parse-source source) nil))
  ([source base-uri]
   (resolver/resolve-document (document/parse-source source)
                              (location/normalize-base-location base-uri))))

(comment
  (set! *warn-on-reflection* true)

  (require '[clojure.java.io :as io])

  (time (parse (io/input-stream "test/bob.yaml"))))
