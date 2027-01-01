(ns flaunt.impl.document
  "Document parsing and OpenAPI version validation."
  (:require [clj-yaml.core :as yaml]
            [clojure.string :as str]
            [flaunt.impl.data :as data])
  (:import [java.io InputStream InputStreamReader]))

(defn supported-version-key
  "Returns the supported OpenAPI feature-set keyword for `version`, or nil."
  [version]
  (when (string? version)
    (when-let [[_ minor] (re-matches #"^3\.([012])\.\d+$" version)]
      (keyword (str "3." minor)))))

(defn unsupported-version-error
  "Builds the exception thrown for an unsupported or malformed OpenAPI version."
  [version field]
  (ex-info (str "Unsupported OpenAPI version " (pr-str version)
                " in field " (pr-str field)
                "; supported versions are 3.0.x, 3.1.x, and 3.2.x")
           {:type :unsupported-version
            :version version
            :field field
            :supported-versions ["3.0.x" "3.1.x" "3.2.x"]}))

(defn validate-document-version
  "Rejects documents that declare an unsupported or malformed OpenAPI version."
  [doc]
  (when (map? doc)
    (cond
      (contains? doc "openapi")
      (let [version (get doc "openapi")]
        (when-not (supported-version-key version)
          (throw (unsupported-version-error version "openapi"))))

      (contains? doc "swagger")
      (throw (unsupported-version-error (get doc "swagger") "swagger"))))
  doc)

(defn oas-version
  "Returns the supported OpenAPI feature-set keyword for `doc`, defaulting to `:3.1`."
  [doc]
  (validate-document-version doc)
  (if (and (map? doc) (contains? doc "openapi"))
    (supported-version-key (get doc "openapi"))
    :3.1))

(defn parse-document
  "Parses YAML or JSON from a string or input stream into plain Clojure data."
  [source]
  (when (and (string? source) (str/blank? source))
    (throw (ex-info "Cannot parse an empty document" {:type :parse-error})))
  (try
    (-> (if (string? source)
          (yaml/parse-string source :keywords false)
          (yaml/parse-stream (InputStreamReader. ^InputStream source "UTF-8")
                             :keywords false))
        data/normalize-data
        validate-document-version)
    (catch Exception e
      (if (= :unsupported-version (:type (ex-data e)))
        (throw e)
        (throw (ex-info (str "Failed to parse YAML/JSON document: " (Exception/.getMessage e))
                        {:type :parse-error}
                        e))))))

(defn parse-source
  "Parses a supported input source into a document."
  [source]
  (if (or (string? source) (instance? InputStream source))
    (parse-document source)
    (throw (ex-info (str "Unsupported source type: " (type source))
                    {:type :unsupported-source
                     :source-type (type source)}))))
