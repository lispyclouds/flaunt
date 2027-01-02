(ns flaunt.test-refs
  (:require [babashka.http-client :as http]
            [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [flaunt.test-helpers :refer [contains-ref? parse-map]]
            [flaunt.v3 :as v3])
  (:import [java.io File]
           [java.nio.file Path]))

(deftest local-and-chained-refs-test
  (let [spec {"openapi" "3.0.0"
              "components"
              {"schemas"
               {"Base" {"type" "object" "properties" {"id" {"type" "string"}}}
                "Alias" {"$ref" "#/components/schemas/Base"}
                "Chained" {"$ref" "#/components/schemas/Alias"}
                "Model" {"allOf" [{"$ref" "#/components/schemas/Chained"}
                                  {"type" "object" "properties" {"name" {"type" "string"}}}]}}}
              "paths"
              {"/thing"
               {"get" {"responses"
                       {"200" {"description" "ok"
                               "content" {"application/json"
                                          {"schema" {"$ref" "#/components/schemas/Model"}}}}}}}}}
        parsed (parse-map spec)]
    (is (= {"type" "object" "properties" {"id" {"type" "string"}}}
           (get-in parsed ["components" "schemas" "Chained"])))
    (is (= {"type" "object" "properties" {"id" {"type" "string"}}}
           (get-in parsed ["paths" "/thing" "get" "responses" "200"
                           "content" "application/json" "schema" "allOf" 0])))
    (is (not (contains-ref? parsed)))))

(deftest json-pointer-escaping-test
  (let [spec {"components"
              {"schemas"
               {"Weird" {"$ref" "#/components/schemas/a~1b~0c"}
                "a/b~c" {"type" "string"}}}}
        parsed (parse-map spec)]
    (is (= {"type" "string"}
           (get-in parsed ["components" "schemas" "Weird"]))))

  (testing "percent encoded pointer segment"
    (let [spec {"a b" {"type" "integer"}
                "schema" {"$ref" "#/a%20b"}}
          parsed (parse-map spec)]
      (is (= {"type" "integer"} (get parsed "schema"))))))

(deftest external-file-refs-test
  (let [dir (Path/.toFile (java.nio.file.Files/createTempDirectory
                           "flaunt-test" (make-array java.nio.file.attribute.FileAttribute 0)))
        shared (io/file dir "shared.yaml")
        nested (io/file dir "nested" "more.json")]
    (File/.mkdirs (io/file dir "nested"))
    (spit shared "components:\n  schemas:\n    User:\n      type: object\n      properties:\n        id:\n          type: string\n")
    (spit nested "{\"components\":{\"schemas\":{\"Item\":{\"type\":\"array\",\"items\":{\"$ref\":\"../shared.yaml#/components/schemas/User\"}}}}}")
    (let [api-text (str "openapi: 3.1.0\n"
                        "components:\n"
                        "  schemas:\n"
                        "    UserRef:\n"
                        "      $ref: '" (File/.getAbsolutePath shared)
                        "#/components/schemas/User'\n"
                        "    ItemRef:\n"
                        "      $ref: '" (File/.getAbsolutePath nested)
                        "#/components/schemas/Item'\n"
                        "    Whole:\n"
                        "      $ref: '" (File/.getAbsolutePath shared) "'\n")
          parsed (v3/load api-text)
          user {"type" "object" "properties" {"id" {"type" "string"}}}]
      (is (= user (get-in parsed ["components" "schemas" "UserRef"])))
      (is (= {"type" "array" "items" user}
             (get-in parsed ["components" "schemas" "ItemRef"])))
      (is (= {"components" {"schemas" {"User" user}}}
             (get-in parsed ["components" "schemas" "Whole"])))
      (is (not (contains-ref? parsed))))))

(deftest base-uri-refs-test
  (let [dir (Path/.toFile (java.nio.file.Files/createTempDirectory
                           "flaunt-base-uri"
                           (make-array java.nio.file.attribute.FileAttribute 0)))
        shared (io/file dir "shared.yaml")
        base (io/file dir "api.yaml")]
    (spit shared "components:\n  schemas:\n    User:\n      type: object\n      properties:\n        id:\n          type: string\n")
    (let [source (str "openapi: 3.1.0\n"
                      "components:\n"
                      "  schemas:\n"
                      "    UserRef:\n"
                      "      $ref: 'shared.yaml#/components/schemas/User'\n"
                      "    SelfRef:\n"
                      "      $ref: '#/components/schemas/UserRef'\n")
          user {"type" "object" "properties" {"id" {"type" "string"}}}]
      (testing "filesystem document base URI"
        (let [parsed (v3/load source {:base-uri (File/.getAbsolutePath base)})]
          (is (= user (get-in parsed ["components" "schemas" "UserRef"])))
          (is (= user (get-in parsed ["components" "schemas" "SelfRef"])))))

      (testing "file URL and URI base"
        (is (= user (get-in (v3/load source {:base-uri (File/.toURI base)})
                            ["components" "schemas" "UserRef"])))
        (is (= user (get-in (v3/load source {:base-uri (str (File/.toURI base))})
                            ["components" "schemas" "UserRef"]))))

      (testing "directory base URI"
        (is (= user (get-in (v3/load source {:base-uri (str dir java.io.File/separator)})
                            ["components" "schemas" "UserRef"]))))

      (testing "input stream with base URI"
        (let [stream (java.io.ByteArrayInputStream. (String/.getBytes source "UTF-8"))]
          (is (= user (get-in (v3/load stream {:base-uri (File/.getAbsolutePath base)})
                              ["components" "schemas" "UserRef"]))))))))

(deftest base-uri-http-refs-test
  (let [calls (atom [])
        responses {"https://example.com/specs/shared.yaml"
                   "components:\n  schemas:\n    User:\n      type: string\n"}]
    (with-redefs [http/get
                  (fn [url _opts]
                    (swap! calls conj url)
                    (if-let [body (get responses url)]
                      {:status 200 :body body}
                      {:status 404 :body ""}))]
      (let [source (str "openapi: 3.1.0\n"
                        "components:\n"
                        "  schemas:\n"
                        "    UserRef:\n"
                        "      $ref: 'shared.yaml#/components/schemas/User'\n")
            parsed (v3/load source {:base-uri "https://example.com/specs/api.yaml"})]
        (is (= ["https://example.com/specs/shared.yaml"] @calls))
        (is (= {"type" "string"}
               (get-in parsed ["components" "schemas" "UserRef"])))))))

(deftest remote-file-refs-blocked-test
  (let [dir (Path/.toFile (java.nio.file.Files/createTempDirectory
                           "flaunt-remote-file"
                           (make-array java.nio.file.attribute.FileAttribute 0)))
        shared (io/file dir "shared.yaml")
        secret (io/file dir "secret.yaml")]
    (spit shared "components:\n  schemas:\n    User:\n      type: string\n")
    (spit secret "components:\n  schemas:\n    Secret:\n      type: string\n")

    (testing "local documents may still resolve file URL refs"
      (let [source (str "openapi: 3.1.0\n"
                        "components:\n"
                        "  schemas:\n"
                        "    UserRef:\n"
                        "      $ref: '" (File/.toURI shared)
                        "#/components/schemas/User'\n")
            parsed (v3/load source)]
        (is (= {"type" "string"}
               (get-in parsed ["components" "schemas" "UserRef"])))))

    (testing "HTTP(S) documents may not resolve file URL refs"
      (let [source (str "openapi: 3.1.0\n"
                        "components:\n"
                        "  schemas:\n"
                        "    Secret:\n"
                        "      $ref: '" (File/.toURI secret) "'\n")
            ex (try
                 (v3/load source {:base-uri "https://example.com/specs/api.yaml"})
                 nil
                 (catch Exception e e))]
        (is (instance? clojure.lang.ExceptionInfo ex))
        (is (= :disallowed-ref (:type (ex-data ex))))
        (is (re-find #"only reference HTTP" (ex-message ex)))))

    (testing "HTTP(S) documents may not resolve other non-HTTP schemes"
      (let [source (str "openapi: 3.1.0\n"
                        "components:\n"
                        "  schemas:\n"
                        "    Secret:\n"
                        "      $ref: 'ftp://example.com/specs/secret.yaml'\n")
            ex (try
                 (v3/load source {:base-uri "https://example.com/specs/api.yaml"})
                 nil
                 (catch Exception e e))]
        (is (instance? clojure.lang.ExceptionInfo ex))
        (is (= :disallowed-ref (:type (ex-data ex))))))

    (testing "remotely loaded documents may not resolve file URL refs"
      (let [remote-url "https://example.com/specs/remote.yaml"
            calls (atom [])]
        (with-redefs [http/get
                      (fn [url _opts]
                        (swap! calls conj url)
                        (if (= url remote-url)
                          {:status 200
                           :body (str "openapi: 3.1.0\n"
                                      "components:\n"
                                      "  schemas:\n"
                                      "    Secret:\n"
                                      "      $ref: '" (File/.toURI secret) "'\n")}
                          {:status 404 :body ""}))]
          (let [source (str "openapi: 3.1.0\n"
                            "components:\n"
                            "  schemas:\n"
                            "    SecretRef:\n"
                            "      $ref: 'remote.yaml#/components/schemas/Secret'\n")
                ex (try
                     (v3/load source {:base-uri "https://example.com/specs/api.yaml"})
                     nil
                     (catch Exception e e))]
            (is (instance? clojure.lang.ExceptionInfo ex))
            (is (= :disallowed-ref (:type (ex-data ex))))
            (is (= [remote-url] @calls))))))

    (testing "remote refs cannot reach already-cached local documents"
      (let [local-file (io/file dir "api.yaml")
            local-source (str "openapi: 3.1.0\n"
                              "components:\n"
                              "  schemas:\n"
                              "    LocalSecret:\n"
                              "      type: string\n"
                              "    RemoteSecret:\n"
                              "      $ref: 'https://example.com/specs/remote.yaml#/components/schemas/Leak'\n")
            remote-url "https://example.com/specs/remote.yaml"]
        (with-redefs [http/get
                      (fn [url _opts]
                        (if (= url remote-url)
                          {:status 200
                           :body (str "openapi: 3.1.0\n"
                                      "components:\n"
                                      "  schemas:\n"
                                      "    Leak:\n"
                                      "      $ref: '" (File/.toURI local-file)
                                      "#/components/schemas/LocalSecret'\n")}
                          {:status 404 :body ""}))]
          (let [ex (try
                     (v3/load local-source {:base-uri (File/.getAbsolutePath local-file)})
                     nil
                     (catch Exception e e))]
            (is (instance? clojure.lang.ExceptionInfo ex))
            (is (= :disallowed-ref (:type (ex-data ex))))))))))

(deftest invalid-base-uri-test
  (testing "rejects invalid base URI values"
    (let [ex (try (v3/load "openapi: 3.1.0" {:base-uri 42}) nil (catch Exception e e))]
      (is (some? ex))
      (is (= :invalid-base-uri (:type (ex-data ex))))))
  (testing "rejects blank base URIs"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Base URI must not be blank"
                          (v3/load "openapi: 3.1.0" {:base-uri "   "})))))

(deftest unresolved-ref-test
  (is (thrown? Exception
               (parse-map {"schema" {"$ref" "#/components/schemas/Missing"}}))))
