(ns flaunt.impl.spec
  "OpenAPI object fields and reference-sibling metadata."
  (:require [clojure.string :as str]))

(def ref-modes
  "Object positions where a Reference Object or schema `$ref` may appear."
  #{:schema :path-item :parameter :request-body :response :header
    :example :link :callback :security-scheme :media-type})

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
    "pathItems" [:map :path-item]
    "mediaTypes" [:map :media-type]}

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
    "query" :operation
    "additionalOperations" [:map :operation]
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
    "itemSchema" :schema
    "examples" [:map :example]
    "encoding" [:map :encoding]
    "prefixEncoding" :encoding
    "itemEncoding" :encoding}

   :encoding
   {"headers" [:map :header]
    "encoding" [:map :encoding]
    "prefixEncoding" :encoding
    "itemEncoding" :encoding}})

(defn extension-key?
  "Returns true when `k` is a Specification Extension key."
  [k]
  (and (string? k)
       (str/starts-with? k "x-")))

(defn map-mode?
  "Returns true when `mode` describes a map of typed children."
  [mode]
  (and (vector? mode) (= :map (first mode))))

(defn children
  "Returns `[key value mode]` entries for traversable children of `node`."
  [mode node]
  (when (map? node)
    (cond
      (map-mode? mode)
      (let [child-mode (second mode)]
        (map (fn [[k v]] [k v child-mode]) node))

      (= mode :paths)
      (for [[k v] node
            :when (and (string? k) (str/starts-with? k "/"))]
        [k v :path-item])

      (= mode :callback)
      (for [[k v] node
            :when (not (extension-key? k))]
        [k v :path-item])

      (= mode :responses)
      (for [[k v] node
            :when (not (extension-key? k))]
        [k v :response])

      :else
      (let [fields (get object-fields mode)]
        (for [[k v] node
              :let [descriptor (get fields k)]
              :when (and descriptor (not (extension-key? k)))]
          [k v descriptor])))))

(defn ref-sibling-keys
  "Returns the Reference Object sibling keys allowed for a target object type."
  [mode]
  (cond-> []
    (contains? ref-summary-modes mode) (conj "summary")
    (contains? ref-description-modes mode) (conj "description")))
