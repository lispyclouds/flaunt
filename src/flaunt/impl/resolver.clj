(ns flaunt.impl.resolver
  "Context-aware traversal and reference expansion."
  (:require [clojure.string :as str]
            [flaunt.impl.document :as document]
            [flaunt.impl.reference :as reference]
            [flaunt.impl.registry :as registry]
            [flaunt.impl.spec :as spec]))

(declare resolve-node)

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
                        (if (spec/extension-key? k)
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
                        (if (spec/extension-key? k)
                          v
                          (resolve-node ctx v in-progress :response))))
               {}
               node)
    node))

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

(defn- resolve-reference-object-siblings
  "Applies target-appropriate Reference Object siblings to a resolved target."
  [node resolved-target mode]
  (let [siblings (select-keys node (spec/ref-sibling-keys mode))]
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
      (merge base (select-keys node (spec/ref-sibling-keys mode))))))

(defn- resolve-cached-target
  "Resolves a reference target, caching results that do not encounter cycles."
  [ctx base-uri remote? id target target-mode in-progress]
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
                                   target-mode)]
        (when (= before @cycle-count)
          (swap! cache assoc cache-key resolved))
        resolved))))

(defn- resolve-ref-node
  "Resolves a reference node according to the active OpenAPI version and context."
  [ctx node in-progress mode]
  (let [{:keys [ref base-uri remote? id] target :node}
        (reference/resolve-ref-target ctx node mode)]
    (if (contains? in-progress id)
      (resolve-cycle-ref ctx node ref in-progress mode)
      (let [resolved-target (resolve-cached-target ctx base-uri remote? id target mode in-progress)]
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
  (let [fields (get spec/object-fields mode)]
    (if (and fields (map? node))
      (reduce-kv
       (fn [acc k v]
         (if (spec/extension-key? k)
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
  (let [ctx (if (and (= mode :schema) (map? node))
              (registry/enter-schema-context ctx node)
              ctx)]
    (cond
      (= mode :data) node
      (map? node) (cond
                    (and (contains? spec/ref-modes mode) (reference/ref-node? node))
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
      :else node)))

(defn resolve-document
  "Resolves all references in `doc`, whose base location is `location`."
  [doc location]
  (let [resource-registry (registry/make-registry)
        root-resource (registry/register-document! resource-registry doc location :openapi)
        doc-cache (atom {location doc})
        resolved-cache (atom {})
        cycle-count (atom 0)
        ctx {:registry resource-registry
             :base-uri (:base-uri root-resource)
             :remote? (:remote? root-resource)
             :doc-cache doc-cache
             :resolved-cache resolved-cache
             :cycle-count cycle-count
             :oas-version (document/oas-version doc)}]
    (resolve-node ctx doc #{} :openapi)))
