(ns flaunt.test-v3
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [flaunt.test-helpers :refer [contains-ref? parse-map]]
            [flaunt.v3 :as v3]))

(deftest parse-yaml-petstore-test
  (testing "parses YAML and resolves all refs into plain data"
    (let [api (v3/parse (slurp (io/file "test/api.yaml")))
          pet (get-in api ["components" "schemas" "Pet"])
          category (get-in api ["components" "schemas" "Category"])]
      (is (map? api))
      (is (= "3.0.4" (get api "openapi")))
      (is (= "Swagger Petstore - OpenAPI 3.0" (get-in api ["info" "title"])))
      (is (= category (get-in pet ["properties" "category"])))
      (is (= pet (get-in api ["paths"
                              "/pet"
                              "put"
                              "requestBody"
                              "content"
                              "application/json"
                              "schema"])))
      (is (every? string? (keys api)))
      (is (contains? (get api "paths") "/pet"))
      (is (not (contains-ref? api)))
      (is (not= "flatland.ordered.map.OrderedMap" (Class/.getName (class api))))
      (is (not= "flatland.ordered.map.OrderedMap" (Class/.getName (class pet)))))))

(deftest parse-json-petstore-test
  (testing "parses JSON and resolves refs"
    (let [api (v3/parse (slurp (io/file "test/api.json")))
          pet (get-in api ["components" "schemas" "Pet"])]
      (is (= "3.0.0" (get api "openapi")))
      (is (= "Swagger Petstore" (get-in api ["info" "title"])))
      (is (= pet (get-in api ["paths"
                              "/pet"
                              "post"
                              "requestBody"
                              "content"
                              "application/json"
                              "schema"])))
      (is (not (contains-ref? api))))))

(deftest parse-string-and-inputstream-test
  (testing "parses raw YAML and JSON strings"
    (is (= {"openapi" "3.1.0" "info" {"title" "t" "version" "1"}}
           (v3/parse "openapi: 3.1.0\ninfo:\n  title: t\n  version: '1'\n")))
    (is (= {"openapi" "3.1.0" "info" {"title" "t" "version" "1"}}
           (v3/parse "{\"openapi\":\"3.1.0\",\"info\":{\"title\":\"t\",\"version\":\"1\"}}"))))

  (testing "parses an input stream"
    (let [yaml-bytes (String/.getBytes "openapi: 3.1.0\ninfo:\n  title: t\n  version: '1'\n"
                                       "UTF-8")]
      (is (= {"openapi" "3.1.0" "info" {"title" "t" "version" "1"}}
             (v3/parse (java.io.ByteArrayInputStream. yaml-bytes))))))

  (testing "rejects unsupported input types"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Unsupported source type"
                          (v3/parse {"openapi" "3.1.0"})))))

(deftest version-validation-test
  (testing "accepts supported OpenAPI 3.x versions"
    (doseq [version ["3.0.0" "3.0.4" "3.1.0" "3.1.1" "3.2.0" "3.2.1"]]
      (is (= version (get (parse-map {"openapi" version}) "openapi")))))

  (testing "rejects unsupported and malformed OpenAPI versions"
    (doseq [spec [{"openapi" "2.0"}
                  {"openapi" "3.3.0"}
                  {"openapi" "3.1"}
                  {"openapi" "v3.1.0"}
                  {"openapi" 3.1}
                  {"openapi" nil}
                  {"swagger" "2.0"}]]
      (let [ex (try (parse-map spec) nil (catch Exception e e))]
        (is (some? ex))
        (is (instance? clojure.lang.ExceptionInfo ex))
        (is (= :unsupported-version (:type (ex-data ex))))
        (is (re-find #"Unsupported OpenAPI version" (ex-message ex)))))))
