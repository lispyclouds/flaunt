(ns flaunt.impl.registry
  "Per-parse document resources, base URIs, and anchors."
  (:require [clojure.string :as str]
            [flaunt.impl.document :as document]
            [flaunt.impl.fragment :as fragment]
            [flaunt.impl.loader :as loader]
            [flaunt.impl.location :as location]
            [flaunt.impl.spec :as spec]))

(defn make-registry
  "Creates an empty resource registry."
  []
  (atom {:documents {}
         :resources {}
         :aliases {}
         :path-resources {}}))

(defn- schema-keyword
  [node key keyword-key]
  (let [value (or (get node key) (get node keyword-key))]
    (when (and (string? value) (not (str/blank? value)))
      value)))

(defn- schema-id
  [node]
  (when (map? node)
    (schema-keyword node "$id" :$id)))

(defn- schema-anchor
  [node]
  (when (map? node)
    (schema-keyword node "$anchor" :$anchor)))

(defn- duplicate-resource-error
  [uri existing-key key]
  (ex-info (str "Duplicate resource URI: " uri)
           {:type :duplicate-resource-uri
            :uri uri
            :existing-resource existing-key
            :resource key}))

(defn- add-alias!
  [registry uri key]
  (let [existing-key (get-in @registry [:aliases uri])]
    (when (and existing-key (not= existing-key key))
      (throw (duplicate-resource-error uri existing-key key)))
    (swap! registry assoc-in [:aliases uri] key)))

(defn- register-resource!
  [registry resource]
  (let [{:keys [key document-id path base-uri]} resource
        existing-key (get-in @registry [:aliases base-uri])]
    (when (and existing-key (not= existing-key key))
      (throw (duplicate-resource-error base-uri existing-key key)))
    (swap! registry
           (fn [state]
             (-> state
                 (assoc-in [:resources key] resource)
                 (assoc-in [:path-resources document-id path] key)
                 (assoc-in [:aliases base-uri] key))))
    resource))

(defn- add-anchor!
  [registry resource-key anchor node path]
  (swap! registry update-in [:resources resource-key :anchors]
         (fn [anchors]
           (if (contains? anchors anchor)
             anchors
             (assoc anchors anchor {:node node :path path})))))

(defn resource-for-uri
  "Returns the registered resource matching `uri`, or nil."
  [registry uri]
  (when-let [key (get-in @registry [:aliases uri])]
    (get-in @registry [:resources key])))

(defn- disallowed-ref-error
  [ref-str base-location target-location]
  (ex-info (str "HTTP(S) documents may only reference HTTP(S) locations: " ref-str)
           {:type :disallowed-ref
            :ref ref-str
            :base-location base-location
            :target-location target-location}))

(defn- resolve-self-base
  "Resolves an OAS 3.2 root `$self` URI against the retrieval location."
  [doc location]
  (let [self-uri (get doc "$self")]
    (if (and (= :3.2 (document/oas-version doc))
             (string? self-uri)
             (not (str/blank? self-uri)))
      (let [[doc-part _] (location/split-fragment self-uri)]
        (location/resolve-doc-location location doc-part))
      location)))

(defn- resolve-root-schema-id
  [doc location]
  (when-let [id (schema-id doc)]
    (let [[doc-part fragment-part] (location/split-fragment id)
          resolved (if (str/blank? doc-part)
                     location
                     (location/resolve-doc-location location doc-part))]
      {:base-uri resolved
       :anchor fragment-part})))

(defn- openapi-document?
  [doc]
  (and (map? doc)
       (some #(contains? doc %) ["openapi" "swagger" "components" "paths" "webhooks"])))

(defn- root-mode
  [doc requested-mode]
  (if (openapi-document? doc)
    :openapi
    (or requested-mode :openapi)))

(defn- resolve-schema-resource!
  [registry document-id node path current-key id]
  (let [current-resource (get-in @registry [:resources current-key])
        current-base (:base-uri current-resource)
        current-remote? (:remote? current-resource)
        [doc-part fragment-part] (location/split-fragment id)
        resolved (location/resolve-doc-location current-base doc-part)
        existing-key (get-in @registry [:aliases resolved])
        key (cond
              (= existing-key current-key)
              current-key

              existing-key
              (throw (duplicate-resource-error resolved existing-key [document-id path]))

              :else
              [document-id path])]
    (when-not (= key current-key)
      (register-resource! registry
                          {:key key
                           :document-id document-id
                           :path path
                           :node node
                           :base-uri resolved
                           :parent-key current-key
                           :remote? current-remote?
                           :anchors {}}))
    (when (and (seq fragment-part)
               (not (str/starts-with? fragment-part "/")))
      (add-anchor! registry key fragment-part node path))
    key))

(defn- scan-schema-resource!
  [registry document-id node path current-key skip-id?]
  (let [current-key (if skip-id?
                      current-key
                      (if-let [id (schema-id node)]
                        (resolve-schema-resource! registry document-id node path current-key id)
                        current-key))]
    (when-let [anchor (schema-anchor node)]
      (add-anchor! registry current-key anchor node path))
    current-key))

(declare scan-node!)

(defn- scan-field!
  [registry document-id node descriptor path current-key]
  (cond
    (keyword? descriptor)
    (scan-node! registry document-id node descriptor path current-key false)

    (and (vector? descriptor) (= :map (first descriptor)))
    (when (map? node)
      (doseq [[k v] node]
        (scan-node! registry document-id v (second descriptor) (conj path k) current-key false)))

    :else nil))

(defn- scan-node!
  [registry document-id node mode path current-key skip-id?]
  (cond
    (= mode :data) nil

    (map? node)
    (let [current-key (if (= mode :schema)
                        (scan-schema-resource! registry document-id node path current-key skip-id?)
                        current-key)]
      (cond
        (= mode :paths)
        (doseq [[k v] node
                :when (and (string? k) (str/starts-with? k "/"))]
          (scan-node! registry document-id v :path-item (conj path k) current-key false))

        (= mode :callback)
        (doseq [[k v] node
                :when (not (spec/extension-key? k))]
          (scan-node! registry document-id v :path-item (conj path k) current-key false))

        (= mode :responses)
        (doseq [[k v] node
                :when (not (spec/extension-key? k))]
          (scan-node! registry document-id v :response (conj path k) current-key false))

        :else
        (let [fields (get spec/object-fields mode)]
          (when fields
            (doseq [[k v] node
                    :let [descriptor (get fields k)]
                    :when descriptor]
              (scan-field! registry document-id v descriptor (conj path k) current-key))))))

    (sequential? node)
    (doseq [[idx v] (map-indexed vector node)]
      (scan-node! registry document-id v mode (conj path idx) current-key false))

    (set? node)
    (doseq [v node]
      (scan-node! registry document-id v mode path current-key false))

    :else nil))

(defn register-document!
  "Registers `doc` at retrieval `location` and indexes its resources and anchors."
  [registry doc location requested-mode]
  (if-let [entry (get-in @registry [:documents location])]
    (get-in @registry [:resources (:root-key entry)])
    (let [mode (root-mode doc requested-mode)
          root-id (when (= mode :schema)
                    (resolve-root-schema-id doc location))
          base-uri (if root-id
                     (:base-uri root-id)
                     (resolve-self-base doc location))
          key [location []]
          resource (register-resource! registry
                                       {:key key
                                        :document-id location
                                        :path []
                                        :node doc
                                        :base-uri base-uri
                                        :parent-key nil
                                        :remote? (location/http-url? location)
                                        :anchors {}})]
      (add-alias! registry location key)
      (when-let [anchor (:anchor root-id)]
        (when (and (seq anchor) (not (str/starts-with? anchor "/")))
          (add-anchor! registry key anchor doc [])))
      (scan-node! registry location doc mode [] key (boolean root-id))
      (swap! registry assoc-in [:documents location]
             {:location location
              :mode mode
              :root-key key
              :base-uri base-uri})
      (get-in @registry [:resources (:key resource)]))))

(defn load-document-resource!
  "Looks up the resource at `location`, loading it when needed.

  Remote referrers may only access remote resources; this applies after
  registry lookup so embedded resources are still reachable."
  [registry location mode doc-cache referrer-remote? ref-str base-location]
  (if-let [resource (resource-for-uri registry location)]
    (do
      (when (and referrer-remote? (not (:remote? resource)))
        (throw (disallowed-ref-error ref-str base-location location)))
      resource)
    (do
      (when (and referrer-remote? (not (location/http-url? location)))
        (throw (disallowed-ref-error ref-str base-location location)))
      (let [doc (loader/load-document location doc-cache)]
        (register-document! registry doc location mode)
        (resource-for-uri registry location)))))

(defn- find-resource-for-path
  [registry document-id path fallback]
  (let [path-resources (get-in @registry [:path-resources document-id])
        resource-key (some (fn [length]
                             (get path-resources (subvec path 0 length)))
                           (range (count path) -1 -1))]
    (if resource-key
      (get-in @registry [:resources resource-key])
      fallback)))

(defn resolve-target
  "Resolves `fragment` against `resource`, returning target node, path, and resource."
  [registry resource fragment ref-str]
  (let [{:keys [node path]} (fragment/resolve-fragment resource fragment ref-str)
        effective-resource (find-resource-for-path registry
                                                   (:document-id resource)
                                                   path
                                                   resource)]
    {:node node
     :path path
     :resource effective-resource}))

(defn enter-schema-context
  "Returns `ctx` with `:base-uri` updated for a Schema Object's `$id`."
  [ctx node]
  (if-let [id (schema-id node)]
    (let [registry (:registry ctx)
          base-uri (:base-uri ctx)
          current-resource (resource-for-uri registry base-uri)]
      (if (and current-resource
               (identical? (:node current-resource) node))
        ctx
        (let [[doc-part _] (location/split-fragment id)
              resolved (location/resolve-doc-location base-uri doc-part)]
          (assoc ctx :base-uri resolved))))
    ctx))
