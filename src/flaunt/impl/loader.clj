(ns flaunt.impl.loader
  "Loading and caching referenced documents."
  (:require [babashka.http-client :as http]
            [clojure.java.io :as io]
            [flaunt.impl.document :as document]
            [flaunt.impl.location :as location])
  (:import [java.io File]))

(defn load-from-url
  "Fetches and parses an OpenAPI document over HTTP(S)."
  [url]
  (let [response (http/get url {:as :string :throw false})
        status (:status response)]
    (if (and (integer? status) (<= 200 status 299))
      (document/parse-document (:body response))
      (throw (ex-info (str "Failed to load URL: " url " (HTTP " status ")")
                      {:type :load-error
                       :url url
                       :status status})))))

(defn load-from-file
  "Reads and parses an OpenAPI document from a file."
  [path]
  (let [f (io/file path)]
    (when-not (File/.isFile f)
      (throw (ex-info (str "File not found: " path)
                      {:type :load-error
                       :path path})))
    (document/parse-document (slurp f :encoding "UTF-8"))))

(defn load-location
  "Loads a document from a file path or HTTP(S) URL."
  [location]
  (if (location/http-url? location)
    (load-from-url location)
    (load-from-file location)))

(defn load-document
  "Loads a document by location, memoizing it in `doc-cache`."
  [location doc-cache]
  (if-let [entry (find @doc-cache location)]
    (val entry)
    (let [doc (load-location location)]
      (swap! doc-cache assoc location doc)
      doc)))
