(ns flaunt.v3
  "OpenAPI 3+ parser with full reference resolution."
  (:refer-clojure :exclude [load])
  (:require [flaunt.impl.document :as document]
            [flaunt.impl.location :as location]
            [flaunt.impl.resolver :as resolver]))

(defn load
  "Parses an OpenAPI document from a YAML/JSON string or input stream and returns a fully resolved, inlined Clojure map.

  Optionally accepts an options map. `:base-uri` may be a string or `java.net.URI` used as the document's retrieval URI for resolving relative references."
  ([source]
   (load source {}))
  ([source {:keys [base-uri]}]
   (resolver/resolve-document (document/parse-source source)
                              (location/normalize-base-location base-uri))))

(comment
  (set! *warn-on-reflection* true)

  (require '[clojure.java.io :as io])

  (time (load (io/input-stream "test/bob.yaml"))))
