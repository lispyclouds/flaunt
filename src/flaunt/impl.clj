(ns flaunt.impl
  "Internal implementation details, not for public use."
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
        normalize-data
        validate-document-version)
    (catch Exception e
      (if (= :unsupported-version (:type (ex-data e)))
        (throw e)
        (throw (ex-info (str "Failed to parse YAML/JSON document: " (Exception/.getMessage e))
                        {:type :parse-error}
                        e))))))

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

(declare resolve-node)

(def ref-modes
  "Object positions where a Reference Object or schema `$ref` may appear."
  #{:schema :path-item :parameter :request-body :response :header
    :example :link :callback :security-scheme})

(def ref-summary-modes
  "Object types that define a `summary` field for Reference Object overrides."
  #{:example})

(def ref-description-modes
  "Object types that define a `description` field for Reference Object overrides."
  #{:example :parameter :request-body :response :header :link :security-scheme})

(def object-fields
  "Known nested object fields and traversal modes for each OpenAPI object type."
  {:openapi
   {"paths" :paths
    "webhooks" [:map :path-item]
    "components" :components
    "schema" :schema
    "schemas" [:map :schema]}

   :components
   {"schemas" [:map :schema]
    "responses" [:map :response]
    "parameters" [:map :parameter]
    "examples" [:map :example]
    "requestBodies" [:map :request-body]
    "headers" [:map :header]
    "securitySchemes" [:map :security-scheme]
    "links" [:map :link]
    "callbacks" [:map :callback]
    "pathItems" [:map :path-item]}

   :schema
   {"properties" [:map :schema]
    "patternProperties" [:map :schema]
    "$defs" [:map :schema]
    "definitions" [:map :schema]
    "dependentSchemas" [:map :schema]
    "dependencies" [:map :schema]
    "allOf" :schema
    "anyOf" :schema
    "oneOf" :schema
    "prefixItems" :schema
    "items" :schema
    "additionalProperties" :schema
    "contains" :schema
    "not" :schema
    "if" :schema
    "then" :schema
    "else" :schema
    "propertyNames" :schema
    "unevaluatedItems" :schema
    "unevaluatedProperties" :schema
    "contentSchema" :schema}

   :path-item
   {"get" :operation
    "put" :operation
    "post" :operation
    "delete" :operation
    "options" :operation
    "head" :operation
    "patch" :operation
    "trace" :operation
    "parameters" :parameter}

   :operation
   {"parameters" :parameter
    "requestBody" :request-body
    "responses" :responses
    "callbacks" [:map :callback]}

   :parameter
   {"schema" :schema
    "examples" [:map :example]
    "content" [:map :media-type]}

   :header
   {"schema" :schema
    "examples" [:map :example]
    "content" [:map :media-type]}

   :request-body
   {"content" [:map :media-type]}

   :response
   {"headers" [:map :header]
    "content" [:map :media-type]
    "links" [:map :link]}

   :media-type
   {"schema" :schema
    "examples" [:map :example]
    "encoding" [:map :encoding]}

   :encoding
   {"headers" [:map :header]}})

(defn- extension-key?
  "Returns true when `k` is a Specification Extension key."
  [k]
  (and (string? k)
       (str/starts-with? k "x-")))

(defn- resolve-map-values
  "Resolves every value in a map of typed OpenAPI or Schema Objects."
  [ctx node in-progress mode]
  (if (map? node)
    (reduce-kv (fn [acc k v]
                 (assoc acc k (resolve-node ctx v in-progress mode)))
               {}
               node)
    node))

(defn- resolve-path-map
  "Resolves path items in a Paths Object map."
  [ctx node in-progress]
  (if (map? node)
    (reduce-kv (fn [acc k v]
                 (assoc acc k
                        (if (and (string? k) (str/starts-with? k "/"))
                          (resolve-node ctx v in-progress :path-item)
                          v)))
               {}
               node)
    node))

(defn- resolve-callback-map
  "Resolves path items in a Callback Object map."
  [ctx node in-progress]
  (if (map? node)
    (reduce-kv (fn [acc k v]
                 (assoc acc k
                        (if (extension-key? k)
                          v
                          (resolve-node ctx v in-progress :path-item))))
               {}
               node)
    node))

(defn- resolve-responses-map
  "Resolves response entries in a Responses Object map."
  [ctx node in-progress]
  (if (map? node)
    (reduce-kv (fn [acc k v]
                 (assoc acc k
                        (if (extension-key? k)
                          v
                          (resolve-node ctx v in-progress :response))))
               {}
               node)
    node))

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

(defn- resolve-schema-ref-siblings
  "Resolves OpenAPI 3.1 schema `$ref` siblings alongside the target."
  [ctx node resolved-target in-progress]
  (let [siblings (dissoc node "$ref")]
    (if (empty? siblings)
      resolved-target
      (let [resolved-siblings (resolve-node ctx siblings in-progress :schema)]
        (if (contains? resolved-siblings "allOf")
          (update resolved-siblings "allOf"
                  (fn [sibling-all-of]
                    (if (sequential? sibling-all-of)
                      (into [resolved-target] sibling-all-of)
                      [resolved-target sibling-all-of])))
          (assoc resolved-siblings "allOf" [resolved-target]))))))

(defn- ref-sibling-keys
  "Returns the Reference Object sibling keys allowed for a target object type."
  [mode]
  (cond-> []
    (contains? ref-summary-modes mode) (conj "summary")
    (contains? ref-description-modes mode) (conj "description")))

(defn- resolve-reference-object-siblings
  "Applies target-appropriate Reference Object siblings to a resolved target."
  [node resolved-target mode]
  (let [siblings (select-keys node (ref-sibling-keys mode))]
    (if (and (seq siblings) (map? resolved-target))
      (merge resolved-target siblings)
      resolved-target)))

(defn- resolve-path-item-siblings
  "Merges resolved Path Item siblings with the referenced path item."
  [ctx node resolved-target in-progress]
  (let [siblings (dissoc node "$ref")]
    (if (and (seq siblings) (map? resolved-target))
      (merge resolved-target
             (resolve-node ctx siblings in-progress :path-item))
      resolved-target)))

(defn- resolve-cycle-ref
  "Returns a finite reference marker preserving context-appropriate siblings."
  [ctx node ref in-progress mode]
  (swap! (:cycle-count ctx) inc)
  (let [base {"$ref" ref}]
    (cond
      (= mode :path-item)
      (merge base (resolve-node ctx (dissoc node "$ref") in-progress :path-item))

      (= (:oas-version ctx) :3.0)
      base

      (= mode :schema)
      (merge base (resolve-node ctx (dissoc node "$ref") in-progress :schema))

      :else
      (merge base (select-keys node (ref-sibling-keys mode))))))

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
      (let [resolved-target (resolve-cached-target ctx location id target mode in-progress)]
        (cond
          (= mode :path-item)
          (resolve-path-item-siblings ctx node resolved-target in-progress)

          (= (:oas-version ctx) :3.0)
          resolved-target

          (= mode :schema)
          (resolve-schema-ref-siblings ctx node resolved-target in-progress)

          :else
          (resolve-reference-object-siblings node resolved-target mode))))))

(defn- resolve-field
  "Resolves a field value according to its traversal descriptor."
  [ctx value in-progress descriptor]
  (cond
    (keyword? descriptor)
    (resolve-node ctx value in-progress descriptor)

    (and (vector? descriptor) (= :map (first descriptor)))
    (resolve-map-values ctx value in-progress (second descriptor))

    :else value))

(defn- resolve-object-fields-node
  "Resolves known nested fields in an OpenAPI or Schema Object map."
  [ctx node in-progress mode]
  (let [fields (get object-fields mode)]
    (if (and fields (map? node))
      (reduce-kv
       (fn [acc k v]
         (if (extension-key? k)
           acc
           (if-let [descriptor (get fields k)]
             (assoc acc k (resolve-field ctx v in-progress descriptor))
             acc)))
       node
       node)
      node)))

(defn resolve-node
  "Recursively resolves all `$ref`s in `node`."
  [ctx node in-progress mode]
  (cond
    (= mode :data) node
    (map? node) (cond
                  (and (contains? ref-modes mode) (ref-node? node))
                  (resolve-ref-node ctx node in-progress mode)

                  (= mode :paths)
                  (resolve-path-map ctx node in-progress)

                  (= mode :callback)
                  (resolve-callback-map ctx node in-progress)

                  (= mode :responses)
                  (resolve-responses-map ctx node in-progress)

                  :else
                  (resolve-object-fields-node ctx node in-progress mode))
    (sequential? node) (mapv #(resolve-node ctx % in-progress mode) node)
    (set? node) (into #{} (map #(resolve-node ctx % in-progress mode)) node)
    :else node))

(defn oas-version
  "Returns the supported OpenAPI feature-set keyword for `doc`, defaulting to `:3.1`."
  [doc]
  (validate-document-version doc)
  (if (and (map? doc) (contains? doc "openapi"))
    (supported-version-key (get doc "openapi"))
    :3.1))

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
    (resolve-node ctx doc #{} :openapi)))

(comment
  (set! *warn-on-reflection* true))
