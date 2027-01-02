(ns flaunt.impl.resolver
  "Context-aware traversal and reference expansion."
  (:require [clojure.string :as str]
            [flaunt.impl.document :as document]
            [flaunt.impl.reference :as reference]
            [flaunt.impl.registry :as registry]
            [flaunt.impl.spec :as spec]))

(declare resolve-node)

(defn- escape-pointer-token
  [token]
  (-> (str token)
      (str/replace "~" "~0")
      (str/replace "/" "~1")))

(defn- path->pointer
  "Returns a local JSON Pointer for an output `path`."
  [path]
  (if (seq path)
    (str "#/" (str/join "/" (map escape-pointer-token path)))
    "#"))

(defn- resolve-map-values
  "Resolves every value in a map of typed OpenAPI or Schema Objects."
  [ctx node in-progress mode path]
  (if (map? node)
    (reduce-kv (fn [acc k v]
                 (assoc acc k (resolve-node ctx v in-progress mode (conj path k))))
               {}
               node)
    node))

(defn- resolve-path-map
  "Resolves path items in a Paths Object map."
  [ctx node in-progress path]
  (if (map? node)
    (reduce-kv (fn [acc k v]
                 (assoc acc k
                        (if (and (string? k) (str/starts-with? k "/"))
                          (resolve-node ctx v in-progress :path-item (conj path k))
                          v)))
               {}
               node)
    node))

(defn- resolve-callback-map
  "Resolves path items in a Callback Object map."
  [ctx node in-progress path]
  (if (map? node)
    (reduce-kv (fn [acc k v]
                 (assoc acc k
                        (if (spec/extension-key? k)
                          v
                          (resolve-node ctx v in-progress :path-item (conj path k)))))
               {}
               node)
    node))

(defn- resolve-responses-map
  "Resolves response entries in a Responses Object map."
  [ctx node in-progress path]
  (if (map? node)
    (reduce-kv (fn [acc k v]
                 (assoc acc k
                        (if (spec/extension-key? k)
                          v
                          (resolve-node ctx v in-progress :response (conj path k)))))
               {}
               node)
    node))

(defn- resolve-schema-ref-siblings
  "Resolves OpenAPI 3.1 schema `$ref` siblings alongside the target."
  [ctx node resolved-target in-progress path]
  (let [siblings (dissoc node "$ref")]
    (if (empty? siblings)
      resolved-target
      (let [has-all-of? (contains? siblings "allOf")
            other-siblings (dissoc siblings "allOf")
            resolved-other (resolve-node ctx other-siblings in-progress :schema path)
            resolved-all-of (when has-all-of?
                              (let [all-of (get siblings "allOf")]
                                (if (sequential? all-of)
                                  (mapv (fn [idx item]
                                          (resolve-node ctx item in-progress :schema
                                                        (conj path "allOf" (inc idx))))
                                        (range)
                                        all-of)
                                  (resolve-node ctx all-of in-progress :schema
                                                (conj path "allOf" 1)))))]
        (if has-all-of?
          (assoc resolved-other "allOf"
                 (if (sequential? resolved-all-of)
                   (into [resolved-target] resolved-all-of)
                   [resolved-target resolved-all-of]))
          (assoc resolved-other "allOf" [resolved-target]))))))

(defn- resolve-reference-object-siblings
  "Applies target-appropriate Reference Object siblings to a resolved target."
  [node resolved-target mode]
  (let [siblings (select-keys node (spec/ref-sibling-keys mode))]
    (if (and (seq siblings) (map? resolved-target))
      (merge resolved-target siblings)
      resolved-target)))

(defn- resolve-path-item-siblings
  "Merges resolved Path Item siblings with the referenced path item."
  [ctx node resolved-target in-progress path]
  (let [siblings (dissoc node "$ref")]
    (if (and (seq siblings) (map? resolved-target))
      (merge resolved-target
             (resolve-node ctx siblings in-progress :path-item path))
      resolved-target)))

(defn- schema-target-path
  "Returns the output path where a schema `$ref` target will be inlined."
  [ctx node mode path]
  (if (and (= mode :schema)
           (not= (:oas-version ctx) :3.0)
           (seq (dissoc node "$ref")))
    (conj path "allOf" 0)
    path))

(defn- cycle-marker-ref
  "Returns a finite cycle marker `$ref` that exists in the parsed output."
  [ctx id ref]
  (let [target-doc (first id)
        target-path (second id)]
    (if (= target-doc (:root-document-id ctx))
      (path->pointer target-path)
      (if-let [output-path (get @(:target-paths ctx) id)]
        (path->pointer output-path)
        ref))))

(defn- resolve-cycle-ref
  "Returns a finite reference marker preserving context-appropriate siblings."
  [ctx node ref in-progress mode path]
  (swap! (:cycle-count ctx) inc)
  (let [base {"$ref" ref}]
    (cond
      (= mode :path-item)
      (merge base (resolve-node ctx (dissoc node "$ref") in-progress :path-item path))

      (= (:oas-version ctx) :3.0)
      base

      (= mode :schema)
      (merge base (resolve-node ctx (dissoc node "$ref") in-progress :schema path))

      :else
      (merge base (select-keys node (spec/ref-sibling-keys mode))))))

(defn- resolve-cached-target
  "Resolves a reference target, caching results that do not encounter cycles."
  [ctx base-uri remote? id target target-mode in-progress path]
  (let [cache (:resolved-cache ctx)
        cache-key [id target-mode]]
    (if-let [entry (find @cache cache-key)]
      (val entry)
      (let [cycle-count (:cycle-count ctx)
            before @cycle-count
            resolved (resolve-node (assoc ctx
                                          :base-uri base-uri
                                          :remote? remote?)
                                   target
                                   (conj in-progress id)
                                   target-mode
                                   path)]
        (when (= before @cycle-count)
          (swap! cache assoc cache-key resolved))
        resolved))))

(defn- resolve-ref-node
  "Resolves a reference node according to the active OpenAPI version and context."
  [ctx node in-progress mode path]
  (let [{:keys [ref base-uri remote? id] target :node}
        (reference/resolve-ref-target ctx node mode)]
    (if (contains? in-progress id)
      (resolve-cycle-ref ctx node (cycle-marker-ref ctx id ref) in-progress mode path)
      (let [target-path (schema-target-path ctx node mode path)]
        (when-not (contains? @(:target-paths ctx) id)
          (swap! (:target-paths ctx) assoc id target-path))
        (let [resolved-target (resolve-cached-target ctx base-uri remote? id target
                                                     mode in-progress target-path)]
          (cond
            (= mode :path-item)
            (resolve-path-item-siblings ctx node resolved-target in-progress path)

            (= (:oas-version ctx) :3.0)
            resolved-target

            (= mode :schema)
            (resolve-schema-ref-siblings ctx node resolved-target in-progress path)

            :else
            (resolve-reference-object-siblings node resolved-target mode)))))))

(defn- resolve-field
  "Resolves a field value according to its traversal descriptor."
  [ctx value in-progress descriptor path]
  (cond
    (keyword? descriptor)
    (resolve-node ctx value in-progress descriptor path)

    (and (vector? descriptor) (= :map (first descriptor)))
    (resolve-map-values ctx value in-progress (second descriptor) path)

    :else value))

(defn- resolve-object-fields-node
  "Resolves known nested fields in an OpenAPI or Schema Object map."
  [ctx node in-progress mode path]
  (let [fields (get spec/object-fields mode)]
    (if (and fields (map? node))
      (reduce-kv
       (fn [acc k v]
         (if (spec/extension-key? k)
           acc
           (if-let [descriptor (get fields k)]
             (assoc acc k (resolve-field ctx v in-progress descriptor (conj path k)))
             acc)))
       node
       node)
      node)))

(defn resolve-node
  "Recursively resolves all `$ref`s in `node` at `path` in the output."
  [ctx node in-progress mode path]
  (let [ctx (if (and (= mode :schema) (map? node))
              (registry/enter-schema-context ctx node)
              ctx)]
    (cond
      (= mode :data) node
      (map? node) (cond
                    (and (contains? spec/ref-modes mode) (reference/ref-node? node))
                    (resolve-ref-node ctx node in-progress mode path)

                    (= mode :paths)
                    (resolve-path-map ctx node in-progress path)

                    (= mode :callback)
                    (resolve-callback-map ctx node in-progress path)

                    (= mode :responses)
                    (resolve-responses-map ctx node in-progress path)

                    :else
                    (resolve-object-fields-node ctx node in-progress mode path))
      (sequential? node)
      (mapv (fn [idx item]
              (resolve-node ctx item in-progress mode (conj path idx)))
            (range)
            node)
      (set? node) (into #{} (map #(resolve-node ctx % in-progress mode path)) node)
      :else node)))

(defn resolve-document
  "Resolves all references in `doc`, whose base location is `location`."
  [doc location]
  (let [resource-registry (registry/make-registry)
        root-resource (registry/register-document! resource-registry doc location :openapi)
        doc-cache (atom {location doc})
        resolved-cache (atom {})
        target-paths (atom {})
        cycle-count (atom 0)
        ctx {:registry resource-registry
             :base-uri (:base-uri root-resource)
             :remote? (:remote? root-resource)
             :root-document-id (:document-id root-resource)
             :target-paths target-paths
             :doc-cache doc-cache
             :resolved-cache resolved-cache
             :cycle-count cycle-count
             :oas-version (document/oas-version doc)}]
    (resolve-node ctx doc #{} :openapi [])))
