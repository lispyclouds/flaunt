(ns flaunt.impl
  "Internal implementation details for flaunt.

  Not for public use."
  (:require [babashka.http-client :as http]
            [clj-yaml.core :as yaml]
            [clojure.java.io :as io]
            [clojure.string :as str])
  (:import [java.io File InputStream InputStreamReader]
           [java.net URI URLDecoder]))

;; ---------------------------------------------------------------------------
;; Data normalization
;; ---------------------------------------------------------------------------

(defn normalize-data
  "Converts parser output into plain Clojure data (maps, vectors, sets)."
  [data]
  (cond
    (map? data)
    (reduce-kv (fn [acc k v]
                 (assoc acc (normalize-data k) (normalize-data v)))
               {}
               data)

    (sequential? data)
    (into [] (map normalize-data) data)

    (set? data)
    (into #{} (map normalize-data) data)

    :else data))

;; ---------------------------------------------------------------------------
;; Parsing documents
;; ---------------------------------------------------------------------------

(defn parse-document
  "Parses YAML or JSON from a string or input stream into plain Clojure data."
  [source]
  (when (and (string? source) (str/blank? source))
    (throw (ex-info "Cannot parse an empty document" {:type :parse-error})))
  (try
    (normalize-data
     (if (string? source)
       (yaml/parse-string source :keywords false)
       (yaml/parse-stream (InputStreamReader. ^InputStream source "UTF-8")
                          :keywords false)))
    (catch Exception e
      (throw (ex-info (str "Failed to parse YAML/JSON document: " (Exception/.getMessage e))
                      {:type :parse-error}
                      e)))))

;; ---------------------------------------------------------------------------
;; JSON pointers
;; ---------------------------------------------------------------------------

(defn unescape-json-pointer-token
  "Unescapes a single JSON Pointer token (`~1` -> `/`, `~0` -> `~`)."
  [token]
  (-> token
      (str/replace "~1" "/")
      (str/replace "~0" "~")))

(defn percent-decode
  "Decodes percent-encoded URI components while preserving literal plus signs."
  [s]
  (if (str/includes? s "%")
    (URLDecoder/decode (str/replace s "+" "%2B") "UTF-8")
    s))

(defn pointer->segments
  "Splits a JSON Pointer (with or without a leading `#`) into segments."
  [pointer]
  (let [pointer (cond
                  (nil? pointer) ""
                  (str/starts-with? pointer "#") (subs pointer 1)
                  :else pointer)]
    (cond
      (= pointer "") []
      (= pointer "/") [""]
      (str/starts-with? pointer "/")
      (->> (subs pointer 1)
           (#(str/split % #"/" -1))
           (mapv (comp unescape-json-pointer-token percent-decode)))
      :else
      ;; Be lenient and accept a bare pointer without the leading slash.
      (->> (str/split pointer #"/" -1)
           (mapv (comp unescape-json-pointer-token percent-decode))))))

(defn segment->key
  "Finds the key in `m` corresponding to a JSON Pointer segment."
  [m segment]
  (let [segment (str segment)]
    (if (contains? m segment)
      segment
      (some (fn [k]
              (when (= (str k) segment)
                k))
            (keys m)))))

(defn get-pointer
  "Resolves a JSON Pointer against `doc`."
  [doc pointer]
  (reduce
   (fn [node segment]
     (cond
       (map? node)
       (let [k (segment->key node segment)]
         (if (and (some? k) (contains? node k))
           (get node k)
           (throw (ex-info (str "JSON pointer segment not found: " segment)
                           {:type :unresolved-ref
                            :pointer pointer
                            :segment segment}))))

       (sequential? node)
       (let [idx (try
                   (Long/parseLong (str segment))
                   (catch Exception _
                     (throw (ex-info (str "Invalid array index in JSON pointer: " segment)
                                     {:type :unresolved-ref
                                      :pointer pointer
                                      :segment segment}))))]
         (if (and (<= 0 idx) (< idx (count node)))
           (nth node idx)
           (throw (ex-info (str "JSON pointer array index out of bounds: " segment)
                           {:type :unresolved-ref
                            :pointer pointer
                            :segment segment}))))

       :else
       (throw (ex-info (str "Cannot traverse into non-collection at pointer segment: " segment)
                       {:type :unresolved-ref
                        :pointer pointer
                        :segment segment}))))
   doc
   (pointer->segments pointer)))

;; ---------------------------------------------------------------------------
;; References and locations
;; ---------------------------------------------------------------------------

(defn http-url?
  [s]
  (and (string? s) (re-find #"(?i)^https?://" s)))

(defn file-url?
  [s]
  (and (string? s) (re-find #"(?i)^file:" s)))

(defn split-ref
  "Splits a `$ref` string into `[document-part fragment]`."
  [ref-str]
  (let [parts (str/split ref-str #"#" 2)]
    (if (= 1 (count parts))
      [(first parts) nil]
      [(first parts) (second parts)])))

(defn ref-node?
  [node]
  (and (map? node)
       (contains? node "$ref")))

(defn url->file
  "Converts a file URL or path string into a `File`."
  [^String url]
  (try
    (File. (URI. url))
    (catch Exception _
      (let [path (str/replace-first url #"(?i)^file:(//)?" "")]
        (File. ^String (percent-decode path))))))

(defn normalize-file-path
  "Returns a canonical absolute path, falling back to the absolute path."
  [^String path]
  (let [f (File. path)]
    (try
      (File/.getCanonicalPath f)
      (catch Exception _
        (File/.getAbsolutePath f)))))

(defn- directory-path?
  [path]
  (or (str/ends-with? path "/")
      (str/ends-with? path File/separator)))

(defn- normalize-base-file-path
  "Normalizes a base file path while preserving directory suffixes."
  [path original]
  (let [normalized (normalize-file-path path)]
    (if (and (directory-path? original)
             (not (directory-path? normalized)))
      (str normalized File/separator)
      normalized)))

(defn- resolve-file-part
  "Resolves a file reference against a base location."
  [base-location doc-part]
  (let [path (percent-decode doc-part)
        f (File. ^String path)]
    (cond
      (File/.isAbsolute f)
      (normalize-file-path path)

      base-location
      (let [base-file (File. ^String base-location)
            base-dir (if (or (File/.isDirectory base-file)
                             (directory-path? base-location))
                       base-file
                       (File/.getParentFile base-file))]
        (if base-dir
          (normalize-file-path (str base-dir File/separator path))
          (normalize-file-path path)))

      :else
      (normalize-file-path path))))

(defn- resolve-http-part
  "Resolves a relative HTTP reference against a base URL."
  [base-location ^String doc-part]
  (if (and base-location (http-url? base-location))
    (URI/.toString (URI/.resolve (URI. ^String base-location) doc-part))
    doc-part))

(defn resolve-doc-location
  "Resolves the document part of a reference against the current location."
  [base-location doc-part]
  (cond
    (or (nil? doc-part) (= "" doc-part)) base-location
    (http-url? doc-part) doc-part
    (file-url? doc-part) (normalize-file-path (str (url->file doc-part)))
    (and base-location (http-url? base-location)) (resolve-http-part base-location doc-part)
    :else (resolve-file-part base-location doc-part)))

(defn normalize-base-location
  "Normalizes a public base URI into an internal document location."
  [base-uri]
  (cond
    (nil? base-uri)
    nil

    (instance? URI base-uri)
    (normalize-base-location (str base-uri))

    (string? base-uri)
    (cond
      (str/blank? base-uri)
      (throw (ex-info "Base URI must not be blank"
                      {:type :invalid-base-uri
                       :base-uri base-uri}))

      (http-url? base-uri)
      base-uri

      (file-url? base-uri)
      (normalize-base-file-path (str (url->file base-uri)) base-uri)

      :else
      (normalize-base-file-path base-uri base-uri))

    :else
    (throw (ex-info (str "Unsupported base URI type: " (type base-uri))
                    {:type :invalid-base-uri
                     :base-uri base-uri
                     :base-uri-type (type base-uri)}))))

;; ---------------------------------------------------------------------------
;; Loading documents
;; ---------------------------------------------------------------------------

(defn load-from-url
  "Fetches and parses an OpenAPI document over HTTP(S)."
  [url]
  (let [response (http/get url {:as :string :throw false})
        status (:status response)]
    (if (and (integer? status) (<= 200 status 299))
      (parse-document (:body response))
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
    (parse-document (slurp f :encoding "UTF-8"))))

(defn load-location
  "Loads a document from a file path or HTTP(S) URL."
  [location]
  (if (http-url? location)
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

;; ---------------------------------------------------------------------------
;; Source loading for `parse`
;; ---------------------------------------------------------------------------

(defn parse-source
  "Parses a supported input source into a document."
  [source]
  (if (or (string? source) (instance? InputStream source))
    (parse-document source)
    (throw (ex-info (str "Unsupported source type: " (type source))
                    {:type :unsupported-source
                     :source-type (type source)}))))

;; ---------------------------------------------------------------------------
;; Reference resolution
;; ---------------------------------------------------------------------------

(defn find-anchor
  "Finds a JSON Schema `$anchor` (or plain-name `$id` fragment) in `node`."
  [node anchor]
  (cond
    (map? node)
    (let [node-anchor (or (get node :$anchor) (get node "$anchor"))
          node-id (or (get node :$id) (get node "$id"))]
      (if (or (= anchor node-anchor)
              (and (string? node-id)
                   (str/ends-with? node-id (str "#" anchor))))
        node
        (some #(find-anchor % anchor) (vals node))))

    (sequential? node)
    (some #(find-anchor % anchor) node)

    :else nil))

(defn resolve-fragment
  "Resolves a URI fragment against a document."
  [doc fragment ref-str]
  (cond
    (or (nil? fragment) (= "" fragment)) doc
    (str/starts-with? fragment "/") (try
                                      (get-pointer doc fragment)
                                      (catch Exception e
                                        (throw (ex-info (str "Unable to resolve reference: " ref-str)
                                                        {:type :unresolved-ref
                                                         :ref ref-str}
                                                        e))))
    :else
    (let [anchor (percent-decode fragment)
          target (find-anchor doc anchor)]
      (when-not target
        (throw (ex-info (str "Unable to resolve reference: " ref-str)
                        {:type :unresolved-ref
                         :ref ref-str})))
      target)))

(declare resolve-node resolve-schema-entry resolve-schema-map-node resolve-path-item-map-node)

(def schema-map-keywords
  #{"properties" "patternProperties" "$defs" "definitions" "dependentSchemas" "dependencies"})

(def schema-array-keywords
  #{"allOf" "anyOf" "oneOf" "prefixItems"})

(def schema-value-keywords
  #{"items" "additionalProperties" "contains" "not" "if" "then" "else" "propertyNames" "unevaluatedItems" "unevaluatedProperties" "contentSchema"})

(def schema-data-keywords
  #{"default" "enum" "example" "examples" "const"})

(def generic-data-keywords
  #{"example" "value"})

(defn- resolve-ref-target
  "Resolves a reference node to its target location and value."
  [ctx node]
  (let [ref-str (get node "$ref")]
    (when-not (string? ref-str)
      (throw (ex-info (str "Invalid $ref value: " (pr-str ref-str))
                      {:type :invalid-ref
                       :ref ref-str})))
    (let [[doc-part fragment] (split-ref ref-str)
          target-location (resolve-doc-location (:location ctx) doc-part)
          target-doc (load-document target-location (:doc-cache ctx))
          target-node (resolve-fragment target-doc fragment ref-str)]
      {:ref ref-str
       :location target-location
       :fragment fragment
       :node target-node
       :id [target-location fragment]})))

(defn- resolve-schema-map-values
  "Resolves the schema values of a map of schemas."
  [ctx node in-progress]
  (if (map? node)
    (reduce-kv (fn [acc k v]
                 (assoc acc k (resolve-node ctx v in-progress :schema)))
               {}
               node)
    node))

(defn- resolve-schema-ref-siblings
  "Resolves OpenAPI 3.1 schema `$ref` siblings alongside the target."
  [ctx node resolved-target in-progress]
  (let [siblings (dissoc node "$ref")]
    (if (empty? siblings)
      resolved-target
      (let [resolved-siblings (reduce-kv
                               (fn [acc k v]
                                 (assoc acc k (resolve-schema-entry ctx k v in-progress)))
                               {}
                               siblings)]
        (if (contains? resolved-siblings "allOf")
          (update resolved-siblings "allOf"
                  (fn [sibling-all-of]
                    (if (sequential? sibling-all-of)
                      (into [resolved-target] sibling-all-of)
                      [resolved-target sibling-all-of])))
          (assoc resolved-siblings "allOf" [resolved-target]))))))

(defn- resolve-reference-object-siblings
  "Applies allowed summary and description overrides to a resolved Reference Object."
  [ctx node resolved-target in-progress]
  (let [siblings (select-keys node ["summary" "description"])]
    (if (and (seq siblings) (map? resolved-target))
      (reduce-kv (fn [acc k v]
                   (assoc acc k (resolve-node ctx v in-progress :generic)))
                 resolved-target
                 siblings)
      resolved-target)))

(defn- resolve-path-item-siblings
  "Merges resolved Path Item siblings with the referenced path item."
  [ctx node resolved-target in-progress]
  (let [siblings (dissoc node "$ref")]
    (if (and (seq siblings) (map? resolved-target))
      (reduce-kv (fn [acc k v]
                   (assoc acc k (resolve-node ctx v in-progress :generic)))
                 resolved-target
                 siblings)
      resolved-target)))

(defn- resolve-cycle-ref
  "Returns a finite reference marker preserving context-appropriate siblings."
  [ctx node ref in-progress mode]
  (swap! (:cycle-count ctx) inc)
  (let [base {"$ref" ref}]
    (cond
      (= mode :path-item)
      (reduce-kv (fn [acc k v]
                   (if (= k "$ref")
                     acc
                     (assoc acc k (resolve-node ctx v in-progress :generic))))
                 base
                 node)

      (= (:oas-version ctx) :3.0)
      base

      (= mode :schema)
      (reduce-kv (fn [acc k v]
                   (if (= k "$ref")
                     acc
                     (assoc acc k (resolve-schema-entry ctx k v in-progress))))
                 base
                 node)

      :else
      (let [siblings (select-keys node ["summary" "description"])]
        (reduce-kv (fn [acc k v]
                     (assoc acc k (resolve-node ctx v in-progress :generic)))
                   base
                   siblings)))))

(defn- resolve-cached-target
  "Resolves a reference target, caching results that do not encounter cycles."
  [ctx location id target target-mode in-progress]
  (let [cache (:resolved-cache ctx)
        cache-key [id target-mode]]
    (if-let [entry (find @cache cache-key)]
      (val entry)
      (let [cycle-count (:cycle-count ctx)
            before @cycle-count
            resolved (resolve-node (assoc ctx :location location)
                                   target
                                   (conj in-progress id)
                                   target-mode)]
        (when (= before @cycle-count)
          (swap! cache assoc cache-key resolved))
        resolved))))

(defn- resolve-ref-node
  "Resolves a reference node according to the active OpenAPI version and context."
  [ctx node in-progress mode]
  (let [{:keys [ref location id] target :node} (resolve-ref-target ctx node)]
    (if (contains? in-progress id)
      (resolve-cycle-ref ctx node ref in-progress mode)
      (let [target-mode (cond
                          (= mode :schema) :schema
                          (= mode :path-item) :path-item
                          :else :generic)
            resolved-target (resolve-cached-target ctx location id target
                                                   target-mode in-progress)]
        (cond
          (= mode :path-item)
          (resolve-path-item-siblings ctx node resolved-target in-progress)

          (= (:oas-version ctx) :3.0)
          resolved-target

          (= mode :schema)
          (resolve-schema-ref-siblings ctx node resolved-target in-progress)

          :else
          (resolve-reference-object-siblings ctx node resolved-target in-progress))))))

(defn- resolve-generic-entry
  "Resolves a single key/value entry in a generic OpenAPI object."
  [ctx k v in-progress]
  (cond
    (= k "schema")
    (resolve-node ctx v in-progress :schema)

    (= k "schemas")
    (if (map? v)
      (resolve-schema-map-values ctx v in-progress)
      (resolve-node ctx v in-progress :generic))

    (contains? #{"paths" "webhooks" "pathItems"} k)
    (if (map? v)
      (reduce-kv (fn [acc entry-key entry-value]
                   (assoc acc
                          entry-key
                          (resolve-node ctx entry-value in-progress :path-item)))
                 {}
                 v)
      (resolve-node ctx v in-progress :generic))

    (contains? generic-data-keywords k)
    v

    :else
    (resolve-node ctx v in-progress :generic)))

(defn- resolve-generic-map-node
  "Resolves a generic OpenAPI map node."
  [ctx node in-progress]
  (if (ref-node? node)
    (resolve-ref-node ctx node in-progress :generic)
    (reduce-kv (fn [acc k v]
                 (assoc acc k (resolve-generic-entry ctx k v in-progress)))
               {}
               node)))

(defn- resolve-schema-entry
  "Resolves a single key/value entry in a Schema Object."
  [ctx k v in-progress]
  (cond
    (contains? schema-map-keywords k)
    (if (map? v)
      (resolve-schema-map-values ctx v in-progress)
      v)

    (contains? schema-array-keywords k)
    (if (sequential? v)
      (mapv #(resolve-node ctx % in-progress :schema) v)
      (resolve-node ctx v in-progress :schema))

    (contains? schema-value-keywords k)
    (resolve-node ctx v in-progress :schema)

    (contains? schema-data-keywords k)
    v

    :else
    (resolve-node ctx v in-progress :generic)))

(defn- resolve-schema-map-node
  "Resolves a Schema Object map node."
  [ctx node in-progress]
  (if (ref-node? node)
    (resolve-ref-node ctx node in-progress :schema)
    (reduce-kv (fn [acc k v]
                 (assoc acc k (resolve-schema-entry ctx k v in-progress)))
               {}
               node)))

(defn- resolve-path-item-map-node
  "Resolves a Path Item Object map node."
  [ctx node in-progress]
  (if (ref-node? node)
    (resolve-ref-node ctx node in-progress :path-item)
    (reduce-kv (fn [acc k v]
                 (assoc acc k (resolve-node ctx v in-progress :generic)))
               {}
               node)))

(defn resolve-node
  "Recursively resolves all `$ref`s in `node`."
  [ctx node in-progress mode]
  (cond
    (= mode :data) node
    (map? node) (case mode
                  :schema (resolve-schema-map-node ctx node in-progress)
                  :path-item (resolve-path-item-map-node ctx node in-progress)
                  (resolve-generic-map-node ctx node in-progress))
    (sequential? node) (mapv #(resolve-node ctx % in-progress mode) node)
    (set? node) (into #{} (map #(resolve-node ctx % in-progress mode)) node)
    :else node))

(defn oas-version
  "Returns `:3.0` for OpenAPI 3.0.x documents and `:3.1` otherwise."
  [doc]
  (let [version (get doc "openapi")]
    (if (and (string? version)
             (re-find #"^3\.0(?:\.|$)" version))
      :3.0
      :3.1)))

(defn resolve-document
  "Resolves all references in `doc`, whose base location is `location`."
  [doc location]
  (let [doc-cache (atom {location doc})
        resolved-cache (atom {})
        cycle-count (atom 0)
        ctx {:location location
             :doc-cache doc-cache
             :resolved-cache resolved-cache
             :cycle-count cycle-count
             :oas-version (oas-version doc)}]
    (resolve-node ctx doc #{} :generic)))

(comment
  (set! *warn-on-reflection* true))
