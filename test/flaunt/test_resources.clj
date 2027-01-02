(ns flaunt.test-resources
  (:require [babashka.http-client :as http]
            [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [flaunt.test-helpers :refer [parse-map]]
            [flaunt.v3 :as v3])
  (:import [java.io File]
           [java.nio.file Path]))

(deftest self-base-uri-test
  (testing "OAS 3.2 $self sets the base URI for relative refs"
    (let [calls (atom [])
          shared-url "https://example.com/real/spec/shared.yaml"
          source (str "openapi: 3.2.0\n"
                      "$self: 'https://example.com/real/spec/api.yaml'\n"
                      "components:\n"
                      "  schemas:\n"
                      "    UserRef:\n"
                      "      $ref: 'shared.yaml#/components/schemas/User'\n")]
      (with-redefs [http/get
                    (fn [url _opts]
                      (swap! calls conj url)
                      (if (= url shared-url)
                        {:status 200
                         :body "components:\n  schemas:\n    User:\n      type: string\n"}
                        {:status 404 :body ""}))]
        (let [parsed (v3/load source {:base-uri "https://example.com/original/api.yaml"})]
          (is (= [shared-url] @calls))
          (is (= {"type" "string"}
                 (get-in parsed ["components" "schemas" "UserRef"])))))))

  (testing "relative $self resolves against the retrieval URI"
    (let [calls (atom [])
          shared-url "https://example.com/specs/shared.yaml"
          source (str "openapi: 3.2.0\n"
                      "$self: 'specs/api.yaml'\n"
                      "components:\n"
                      "  schemas:\n"
                      "    UserRef:\n"
                      "      $ref: 'shared.yaml#/components/schemas/User'\n")]
      (with-redefs [http/get
                    (fn [url _opts]
                      (swap! calls conj url)
                      (if (= url shared-url)
                        {:status 200
                         :body "components:\n  schemas:\n    User:\n      type: string\n"}
                        {:status 404 :body ""}))]
        (let [parsed (v3/load source {:base-uri "https://example.com/api.yaml"})]
          (is (= [shared-url] @calls))
          (is (= {"type" "string"}
                 (get-in parsed ["components" "schemas" "UserRef"])))))))

  (testing "the $self URI aliases the current document without fetching it"
    (let [source (str "openapi: 3.2.0\n"
                      "$self: 'https://example.com/canonical/api.yaml'\n"
                      "components:\n"
                      "  schemas:\n"
                      "    Base:\n"
                      "      type: string\n"
                      "    Alias:\n"
                      "      $ref: 'https://example.com/canonical/api.yaml#/components/schemas/Base'\n")]
      (with-redefs [http/get
                    (fn [url _opts]
                      (throw (ex-info "Unexpected HTTP request" {:url url})))]
        (let [parsed (v3/load source {:base-uri "https://example.com/retrieval/api.yaml"})]
          (is (= {"type" "string"}
                 (get-in parsed ["components" "schemas" "Alias"])))))))

  (testing "$self only applies to OpenAPI 3.2"
    (let [calls (atom [])
          shared-url "https://example.com/original/shared.yaml"
          source (str "openapi: 3.1.0\n"
                      "$self: 'https://example.com/real/api.yaml'\n"
                      "components:\n"
                      "  schemas:\n"
                      "    UserRef:\n"
                      "      $ref: 'shared.yaml#/components/schemas/User'\n")]
      (with-redefs [http/get
                    (fn [url _opts]
                      (swap! calls conj url)
                      (if (= url shared-url)
                        {:status 200
                         :body "components:\n  schemas:\n    User:\n      type: string\n"}
                        {:status 404 :body ""}))]
        (let [parsed (v3/load source {:base-uri "https://example.com/original/api.yaml"})]
          (is (= [shared-url] @calls))
          (is (= {"type" "string"}
                 (get-in parsed ["components" "schemas" "UserRef"])))))))

  (testing "HTTP(S) documents may declare non-HTTP $self identifiers"
    (let [source (str "openapi: 3.2.0\n"
                      "$self: 'urn:example:spec'\n"
                      "components:\n"
                      "  schemas:\n"
                      "    A:\n"
                      "      type: string\n")
          parsed (v3/load source {:base-uri "https://example.com/api.yaml"})]
      (is (= "string"
             (get-in parsed ["components" "schemas" "A" "type"])))))

  (testing "a non-HTTP $self does not allow reads from disk"
    (let [source (str "openapi: 3.2.0\n"
                      "$self: 'file:///tmp/flaunt-should-not-load/base.yaml'\n"
                      "components:\n"
                      "  schemas:\n"
                      "    Secret:\n"
                      "      $ref: 'secret.yaml'\n")
          ex (try (v3/load source {:base-uri "https://example.com/api.yaml"})
                  nil
                  (catch Exception e e))]
      (is (instance? clojure.lang.ExceptionInfo ex))
      (is (= :disallowed-ref (:type (ex-data ex)))))))

(deftest id-resource-test
  (testing "nested $id resources resolve relative refs and local pointers"
    (with-redefs [http/get
                  (fn [url _opts]
                    (throw (ex-info "Unexpected HTTP request" {:url url})))]
      (let [parsed
            (parse-map
             {"openapi" "3.1.0"
              "components"
              {"schemas"
               {"Base" {"$id" "https://example.com/schemas/base.json"
                        "$defs" {"Local" {"type" "number"}
                                 "Name" {"$anchor" "name"
                                         "type" "string"}}
                        "properties" {"local" {"$ref" "#/$defs/Local"}}}
                "Child" {"$id" "https://example.com/schemas/child.json"
                         "properties" {"name" {"$ref" "base.json#name"}}}
                "Parent" {"$id" "https://example.com/schemas/parent.json"
                          "$defs" {"Inner" {"$id" "inner.json"
                                            "$anchor" "value"
                                            "type" "integer"}}}
                "UseInner" {"$ref" "https://example.com/schemas/inner.json#value"}
                "UseLocal" {"$ref" "https://example.com/schemas/base.json#/$defs/Local"}}}})]
        (is (= {"type" "number"}
               (get-in parsed ["components" "schemas" "Base" "properties" "local"])))
        (is (= "string"
               (get-in parsed ["components" "schemas" "Child" "properties" "name" "type"])))
        (is (= "integer"
               (get-in parsed ["components" "schemas" "UseInner" "type"])))
        (is (= {"type" "number"}
               (get-in parsed ["components" "schemas" "UseLocal"]))))))

  (testing "absolute non-HTTP $id URIs are preserved as resources"
    (let [parsed (parse-map
                  {"openapi" "3.1.0"
                   "components"
                   {"schemas"
                    {"A" {"$id" "urn:example:item"
                          "$anchor" "item"
                          "type" "string"}
                     "B" {"$ref" "urn:example:item#item"}}}})]
      (is (= "string"
             (get-in parsed ["components" "schemas" "B" "type"]))))))

(deftest anchor-scoping-test
  (testing "anchors are scoped to their containing resource"
    (let [parsed (parse-map
                  {"openapi" "3.1.0"
                   "components"
                   {"schemas"
                    {"Root" {"$anchor" "same"
                             "type" "object"}
                     "A" {"$id" "https://example.com/a"
                          "$anchor" "same"
                          "type" "string"}
                     "B" {"$id" "https://example.com/b"
                          "$anchor" "same"
                          "type" "integer"}
                     "UseA" {"$ref" "https://example.com/a#same"}
                     "UseB" {"$ref" "https://example.com/b#same"}
                     "UseRoot" {"$ref" "#same"}}}})]
      (is (= "string"
             (get-in parsed ["components" "schemas" "UseA" "type"])))
      (is (= "integer"
             (get-in parsed ["components" "schemas" "UseB" "type"])))
      (is (= "object"
             (get-in parsed ["components" "schemas" "UseRoot" "type"])))))

  (testing "an anchor in a nested resource is not visible from its parent"
    (let [ex (try
               (parse-map
                {"openapi" "3.1.0"
                 "components"
                 {"schemas"
                  {"A" {"$id" "https://example.com/a"
                        "$anchor" "hidden"
                        "type" "string"}
                   "Bad" {"$ref" "#hidden"}}}})
               nil
               (catch Exception e e))]
      (is (instance? clojure.lang.ExceptionInfo ex))
      (is (= :unresolved-ref (:type (ex-data ex))))))

  (testing "legacy fragment $id anchors are registered"
    (let [parsed (parse-map
                  {"openapi" "3.1.0"
                   "components"
                   {"schemas"
                    {"A" {"$id" "#legacy"
                          "type" "string"}
                     "B" {"$ref" "#legacy"}}}})]
      (is (= "string"
             (get-in parsed ["components" "schemas" "B" "type"]))))))

(deftest literal-data-ignored-by-registry-test
  (let [literal {"$id" "https://example.com/schemas/real"
                 "$anchor" "real-anchor"
                 "$ref" "#/missing"}
        parsed (parse-map
                {"openapi" "3.1.0"
                 "components"
                 {"schemas"
                  {"Real" {"$id" "https://example.com/schemas/real"
                           "$anchor" "real-anchor"
                           "type" "string"}
                   "Holder" {"type" "object"
                             "example" literal
                             "default" literal
                             "x-extra" literal}
                   "UseReal" {"$ref" "https://example.com/schemas/real#real-anchor"}}
                  "examples" {"Ex" {"value" literal}}}})]
    (is (= literal
           (get-in parsed ["components" "schemas" "Holder" "example"])))
    (is (= literal
           (get-in parsed ["components" "schemas" "Holder" "default"])))
    (is (= literal
           (get-in parsed ["components" "schemas" "Holder" "x-extra"])))
    (is (= literal
           (get-in parsed ["components" "examples" "Ex" "value"])))
    (is (= "string"
           (get-in parsed ["components" "schemas" "UseReal" "type"]))))

  (testing "anchors in literal data are not registered"
    (let [ex (try
               (parse-map
                {"openapi" "3.1.0"
                 "components"
                 {"schemas"
                  {"Holder" {"example" {"$anchor" "hidden"}}
                   "Bad" {"$ref" "#hidden"}}}})
               nil
               (catch Exception e e))]
      (is (instance? clojure.lang.ExceptionInfo ex))
      (is (= :unresolved-ref (:type (ex-data ex)))))))

(deftest external-resource-test
  (let [dir (Path/.toFile (java.nio.file.Files/createTempDirectory
                           "flaunt-resources"
                           (make-array java.nio.file.attribute.FileAttribute 0)))
        external (io/file dir "external.yaml")
        schema-doc (io/file dir "schema.yaml")]
    (spit external (str "components:\n"
                        "  schemas:\n"
                        "    Node:\n"
                        "      type: object\n"
                        "      properties:\n"
                        "        name:\n"
                        "          $ref: '#Name'\n"
                        "    Name:\n"
                        "      $anchor: Name\n"
                        "      type: string\n"))
    (spit schema-doc (str "$id: urn:example:schema\n"
                          "$defs:\n"
                          "  Name:\n"
                          "    $anchor: local-name\n"
                          "    type: string\n"
                          "properties:\n"
                          "  name:\n"
                          "    $ref: '#local-name'\n"))

    (testing "anchors in externally referenced OpenAPI fragments resolve"
      (let [source (str "openapi: 3.1.0\n"
                        "components:\n"
                        "  schemas:\n"
                        "    Ref:\n"
                        "      $ref: '" (File/.getAbsolutePath external)
                        "#/components/schemas/Node'\n")
            parsed (v3/load source)]
        (is (= "string"
               (get-in parsed ["components" "schemas" "Ref" "properties" "name" "type"])))))

    (testing "a standalone external schema registers its $id and anchor"
      (let [source (str "openapi: 3.1.0\n"
                        "components:\n"
                        "  schemas:\n"
                        "    Ref:\n"
                        "      $ref: '" (File/.getAbsolutePath schema-doc) "'\n")
            parsed (v3/load source)]
        (is (= "string"
               (get-in parsed ["components" "schemas" "Ref" "properties" "name" "type"])))))))

(deftest remote-urn-id-test
  (testing "HTTP(S) documents may declare non-HTTP $id resources"
    (let [source (str "openapi: 3.1.0\n"
                      "components:\n"
                      "  schemas:\n"
                      "    A:\n"
                      "      $id: 'urn:example:a'\n"
                      "      type: string\n")
          parsed (v3/load source {:base-uri "https://example.com/api.yaml"})]
      (is (= "string"
             (get-in parsed ["components" "schemas" "A" "type"])))))

  (testing "remote documents can still resolve their own embedded urn resource"
    (let [source (str "openapi: 3.1.0\n"
                      "components:\n"
                      "  schemas:\n"
                      "    A:\n"
                      "      $id: 'urn:example:a'\n"
                      "      $defs:\n"
                      "        Name:\n"
                      "          $anchor: name\n"
                      "          type: string\n"
                      "      properties:\n"
                      "        name:\n"
                      "          $ref: '#name'\n")
          parsed (v3/load source {:base-uri "https://example.com/api.yaml"})]
      (is (= "string"
             (get-in parsed ["components" "schemas" "A" "properties" "name"
                             "type"])))))

  (testing "a non-HTTP $id does not allow remote documents to read files"
    (let [source (str "openapi: 3.1.0\n"
                      "components:\n"
                      "  schemas:\n"
                      "    A:\n"
                      "      $id: 'urn:example:a'\n"
                      "      $ref: 'file:///tmp/flaunt-should-not-load.yaml'\n")
          ex (try (v3/load source {:base-uri "https://example.com/api.yaml"})
                  nil
                  (catch Exception e e))]
      (is (instance? clojure.lang.ExceptionInfo ex))
      (is (= :disallowed-ref (:type (ex-data ex)))))))
