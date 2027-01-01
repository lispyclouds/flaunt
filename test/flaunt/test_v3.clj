(ns flaunt.test-v3
  (:require [babashka.http-client :as http]
            [clj-yaml.core :as yaml]
            [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [flaunt.v3 :as v3])
  (:import [java.io File]
           [java.nio.file Path]))

(defn- parse-map
  [spec]
  (v3/parse (yaml/generate-string spec)))

(defn- contains-ref?
  [x]
  (cond
    (map? x) (or (contains? x "$ref")
                 (some contains-ref? (vals x)))
    (sequential? x) (some contains-ref? x)
    (set? x) (some contains-ref? x)
    :else false))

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
          parsed (v3/parse api-text)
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
        (let [parsed (v3/parse source (File/.getAbsolutePath base))]
          (is (= user (get-in parsed ["components" "schemas" "UserRef"])))
          (is (= user (get-in parsed ["components" "schemas" "SelfRef"])))))

      (testing "file URL and URI base"
        (is (= user (get-in (v3/parse source (File/.toURI base))
                            ["components" "schemas" "UserRef"])))
        (is (= user (get-in (v3/parse source (str (File/.toURI base)))
                            ["components" "schemas" "UserRef"]))))

      (testing "directory base URI"
        (is (= user (get-in (v3/parse source (str dir java.io.File/separator))
                            ["components" "schemas" "UserRef"]))))

      (testing "input stream with base URI"
        (let [stream (java.io.ByteArrayInputStream. (String/.getBytes source "UTF-8"))]
          (is (= user (get-in (v3/parse stream (File/.getAbsolutePath base))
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
            parsed (v3/parse source "https://example.com/specs/api.yaml")]
        (is (= ["https://example.com/specs/shared.yaml"] @calls))
        (is (= {"type" "string"}
               (get-in parsed ["components" "schemas" "UserRef"])))))))

(deftest invalid-base-uri-test
  (let [ex (try (v3/parse "openapi: 3.1.0" 42) nil (catch Exception e e))]
    (is (some? ex))
    (is (= :invalid-base-uri (:type (ex-data ex)))))
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Base URI must not be blank"
                        (v3/parse "openapi: 3.1.0" "   "))))

(deftest circular-ref-test
  (testing "direct circular ref"
    (let [spec {"components" {"schemas" {"Loop" {"$ref" "#/components/schemas/Loop"}}}}
          parsed (parse-map spec)]
      (is (= {"$ref" "#/components/schemas/Loop"}
             (get-in parsed ["components" "schemas" "Loop"])))))

  (testing "indirect circular ref"
    (let [spec {"components" {"schemas" {"A" {"$ref" "#/components/schemas/B"}
                                         "B" {"$ref" "#/components/schemas/A"}}}}
          parsed (parse-map spec)]
      (is (= {"$ref" "#/components/schemas/B"}
             (get-in parsed ["components" "schemas" "A"])))
      (is (= {"$ref" "#/components/schemas/A"}
             (get-in parsed ["components" "schemas" "B"])))))

  (testing "self referencing schema property"
    (let [spec {"components" {"schemas" {"Node" {"type" "object"
                                                 "properties" {"next" {"$ref" "#/components/schemas/Node"}}}}}}
          parsed (parse-map spec)]
      (is (= {"type" "object"
              "properties" {"next" {"type" "object"
                                    "properties" {"next" {"$ref" "#/components/schemas/Node"}}}}}
             (get-in parsed ["components" "schemas" "Node"])))))

  (testing "OAS 3.1 schema ref siblings are preserved at the cycle edge"
    (let [spec {"openapi" "3.1.0"
                "components" {"schemas" {"Node" {"type" "object"
                                                 "properties" {"next" {"$ref" "#/components/schemas/Node"
                                                                       "description" "next node"
                                                                       "properties" {"label" {"type" "string"}}}}}}}}
          parsed (parse-map spec)]
      (is (= {"$ref" "#/components/schemas/Node"
              "description" "next node"
              "properties" {"label" {"type" "string"}}}
             (get-in parsed ["components" "schemas" "Node" "properties" "next"
                             "allOf" 0 "properties" "next"])))))

  (testing "OAS 3.1 Reference Object siblings are preserved at the cycle edge"
    (let [spec {"openapi" "3.1.0"
                "components" {"examples" {"Example" {"$ref" "#/components/examples/Example"
                                                     "summary" "recursive"
                                                     "description" "cycle"}}}}
          parsed (parse-map spec)]
      (is (= {"$ref" "#/components/examples/Example"
              "summary" "recursive"
              "description" "cycle"}
             (get-in parsed ["components" "examples" "Example"])))))

  (testing "OAS 3.0 Reference Object siblings are ignored at the cycle edge"
    (let [spec {"openapi" "3.0.4"
                "components" {"examples" {"Example" {"$ref" "#/components/examples/Example"
                                                     "summary" "recursive"}}}}
          parsed (parse-map spec)]
      (is (= {"$ref" "#/components/examples/Example"}
             (get-in parsed ["components" "examples" "Example"])))))

  (testing "external relative circular ref"
    (let [dir (Path/.toFile (java.nio.file.Files/createTempDirectory
                             "flaunt-cycle"
                             (make-array java.nio.file.attribute.FileAttribute 0)))
          shared (io/file dir "shared.yaml")]
      (spit shared (str "components:\n"
                        "  schemas:\n"
                        "    Node:\n"
                        "      type: object\n"
                        "      properties:\n"
                        "        next:\n"
                        "          $ref: 'shared.yaml#/components/schemas/Node'\n"))
      (let [source (str "openapi: 3.1.0\n"
                        "components:\n"
                        "  schemas:\n"
                        "    Ref:\n"
                        "      $ref: '" (File/.getAbsolutePath shared)
                        "#/components/schemas/Node'\n")
            parsed (v3/parse source)]
        (is (= {"type" "object"
                "properties" {"next" {"$ref" "shared.yaml#/components/schemas/Node"}}}
               (get-in parsed ["components" "schemas" "Ref"])))))))

(deftest diamond-ref-test
  (let [spec {"components"
              {"schemas"
               {"Leaf" {"type" "string"}
                "Left" {"properties" {"leaf" {"$ref" "#/components/schemas/Leaf"}}}
                "Right" {"properties" {"leaf" {"$ref" "#/components/schemas/Leaf"}}}
                "Top" {"properties" {"left" {"$ref" "#/components/schemas/Left"}
                                     "right" {"$ref" "#/components/schemas/Right"}}}}}}
        parsed (parse-map spec)]
    (is (= {"type" "string"}
           (get-in parsed ["components" "schemas" "Top" "properties" "left"
                           "properties" "leaf"])))
    (is (= {"type" "string"}
           (get-in parsed ["components" "schemas" "Top" "properties" "right"
                           "properties" "leaf"])))))

(deftest oas-3-0-ref-siblings-ignored-test
  (let [parsed (parse-map
                {"openapi" "3.0.4"
                 "components"
                 {"schemas" {"Base" {"type" "string" "description" "base"}}
                  "responses" {"Ok" {"description" "ok"}}}
                 "paths"
                 {"/thing"
                  {"get"
                   {"responses"
                    {"200" {"$ref" "#/components/responses/Ok"
                            "description" "override"
                            "summary" "ignored"}}}}}
                 "schema" {"$ref" "#/components/schemas/Base"
                           "type" "number"
                           "description" "override"}})]
    (is (= {"type" "string" "description" "base"}
           (get parsed "schema")))
    (is (= {"description" "ok"}
           (get-in parsed ["paths" "/thing" "get" "responses" "200"])))))

(deftest path-item-ref-siblings-test
  (let [parsed (parse-map
                {"openapi" "3.0.4"
                 "paths"
                 {"/target" {"get" {"responses" {"200" {"description" "ok"}}}}
                  "/alias" {"$ref" "#/paths/~1target"
                            "put" {"responses" {"200" {"description" "updated"}}}}}})]
    (is (= {"get" {"responses" {"200" {"description" "ok"}}}
            "put" {"responses" {"200" {"description" "updated"}}}}
           (get-in parsed ["paths" "/alias"])))))

(deftest oas-3-1-reference-object-siblings-test
  (let [parsed (parse-map
                {"openapi" "3.1.1"
                 "components"
                 {"examples"
                  {"Example" {"summary" "base summary"
                              "description" "base description"
                              "value" {"message" "hi"}}}}
                 "paths"
                 {"/thing"
                  {"get"
                   {"responses"
                    {"200"
                     {"description" "ok"
                      "content"
                      {"application/json"
                       {"examples"
                        {"sample" {"$ref" "#/components/examples/Example"
                                   "summary" "override summary"
                                   "description" "override description"
                                   "x-ignored" "ignored"}}}}}}}}}})]
    (is (= {"summary" "override summary"
            "description" "override description"
            "value" {"message" "hi"}}
           (get-in parsed ["paths" "/thing" "get" "responses" "200"
                           "content" "application/json" "examples" "sample"])))))

(deftest oas-3-1-schema-ref-siblings-test
  (let [base {"type" "object"
              "required" ["id"]
              "properties" {"id" {"type" "string"}}}
        parsed (parse-map
                {"openapi" "3.1.0"
                 "components"
                 {"schemas"
                  {"Base" base
                   "Name" {"type" "string"}
                   "Extended" {"$ref" "#/components/schemas/Base"
                               "required" ["name"]
                               "properties" {"name" {"$ref" "#/components/schemas/Name"}}
                               "description" "extended"}
                   "AllOfRef" {"$ref" "#/components/schemas/Base"
                               "allOf" [{"properties" {"extra" {"type" "string"}}}]}}}})]
    (is (= {"allOf" [base]
            "required" ["name"]
            "properties" {"name" {"type" "string"}}
            "description" "extended"}
           (get-in parsed ["components" "schemas" "Extended"])))
    (is (= {"allOf" [base {"properties" {"extra" {"type" "string"}}}]}
           (get-in parsed ["components" "schemas" "AllOfRef"])))))

(deftest literal-example-ref-test
  (let [parsed (parse-map
                {"openapi" "3.1.0"
                 "components"
                 {"schemas"
                  {"Model" {"type" "object"
                            "example" {"$ref" "#/components/schemas/NotAReference"}}}}})]
    (is (= {"$ref" "#/components/schemas/NotAReference"}
           (get-in parsed ["components" "schemas" "Model" "example"])))))

(deftest callback-ref-context-test
  (let [parsed (parse-map
                {"openapi" "3.1.0"
                 "paths"
                 {"/target" {"get" {"responses" {"200" {"description" "target"}}}}
                  "/subscribe"
                  {"post"
                   {"responses" {"200" {"description" "ok"}}
                    "callbacks"
                    {"onEvent" {"$ref" "#/components/callbacks/OnEvent"}}}}}
                 "components"
                 {"callbacks"
                  {"OnEvent"
                   {"{$request.body#/url}"
                    {"$ref" "#/paths/~1target"
                     "put" {"responses" {"200" {"description" "callback"}}}}}}}})]
    (is (= {"get" {"responses" {"200" {"description" "target"}}}
            "put" {"responses" {"200" {"description" "callback"}}}}
           (get-in parsed ["paths" "/subscribe" "post" "callbacks" "onEvent"
                           "{$request.body#/url}"])))))

(deftest object-aware-traversal-test
  (testing "extension and literal data containing $ref-like maps are untouched"
    (let [literal {"$ref" "#/components/schemas/Missing"}
          custom {"schema" literal
                  "paths" {"/x" literal}}
          parsed (parse-map
                  {"openapi" "3.1.0"
                   "x-extension" custom
                   "components"
                   {"schemas"
                    {"Model" {"type" "object"
                              "x-extra" custom
                              "example" literal
                              "examples" [literal]
                              "customKeyword" custom}}
                    "examples" {"Ex" {"value" literal}}
                    "links" {"Link" {"operationId" "op"
                                     "parameters" {"id" literal}
                                     "requestBody" literal}}
                    "responses" {"Resp" {"description" "resp"
                                         "x-response-extension" custom}}}
                   "paths"
                   {"/thing"
                    {"get" {"x-operation-extension" custom
                            "responses" {"200" {"description" "ok"}}}}}})]
      (is (= custom (get parsed "x-extension")))
      (is (= custom (get-in parsed ["components" "schemas" "Model" "x-extra"])))
      (is (= literal (get-in parsed ["components" "schemas" "Model" "example"])))
      (is (= [literal] (get-in parsed ["components" "schemas" "Model" "examples"])))
      (is (= custom (get-in parsed ["components" "schemas" "Model" "customKeyword"])))
      (is (= literal (get-in parsed ["components" "examples" "Ex" "value"])))
      (is (= literal (get-in parsed ["components" "links" "Link" "parameters" "id"])))
      (is (= literal (get-in parsed ["components" "links" "Link" "requestBody"])))
      (is (= custom (get-in parsed ["components" "responses" "Resp"
                                    "x-response-extension"])))
      (is (= custom (get-in parsed ["paths" "/thing" "get"
                                    "x-operation-extension"]))))))

(deftest reference-object-siblings-by-target-test
  (let [parsed (parse-map
                {"openapi" "3.1.0"
                 "components"
                 {"responses"
                  {"Ok"
                   {"description" "base"
                    "content"
                    {"application/json"
                     {"examples"
                      {"sample" {"$ref" "#/components/examples/E"
                                 "summary" "example summary"
                                 "description" "example description"}}}}}}
                  "parameters"
                  {"P" {"name" "id" "in" "query" "schema" {"type" "string"}}}
                  "examples"
                  {"E" {"summary" "base"
                        "description" "base"
                        "value" {"x" 1}}}
                  "links"
                  {"L" {"operationId" "op"}}}
                 "paths"
                 {"/thing"
                  {"get"
                   {"parameters"
                    [{"$ref" "#/components/parameters/P"
                      "summary" "ignored"
                      "description" "parameter description"}]
                    "responses"
                    {"200" {"$ref" "#/components/responses/Ok"
                            "summary" "ignored"
                            "description" "response description"}
                     "201" {"description" "other"
                            "links"
                            {"link" {"$ref" "#/components/links/L"
                                     "summary" "ignored"
                                     "description" "link description"}}}}}}}})]
    (is (= {"name" "id"
            "in" "query"
            "schema" {"type" "string"}
            "description" "parameter description"}
           (get-in parsed ["paths" "/thing" "get" "parameters" 0])))
    (is (= {"description" "response description"
            "content"
            {"application/json"
             {"examples"
              {"sample" {"summary" "example summary"
                         "description" "example description"
                         "value" {"x" 1}}}}}}
           (get-in parsed ["paths" "/thing" "get" "responses" "200"])))
    (is (= {"operationId" "op"
            "description" "link description"}
           (get-in parsed ["paths" "/thing" "get" "responses" "201"
                           "links" "link"])))))

(deftest header-and-encoding-ref-traversal-test
  (let [value-ref {"$ref" "#/components/schemas/Value"}
        request-body {"content"
                      {"application/json"
                       {"schema" {"type" "object"}
                        "encoding"
                        {"field"
                         {"headers"
                          {"X-Header" {"schema" value-ref}}}}}}}
        responses {"200"
                   {"description" "ok"
                    "headers"
                    {"X-Rate" {"schema" value-ref}
                     "X-Ext" {"x-extra" {"$ref" "#/missing"}}}}}
        spec {"openapi" "3.1.0"
              "components" {"schemas" {"Value" {"type" "string"}}}
              "paths" {"/thing" {"post" {"requestBody" request-body
                                         "responses" responses}}}}
        parsed (parse-map spec)]
    (is (= {"type" "string"}
           (get-in parsed ["paths" "/thing" "post" "requestBody" "content"
                           "application/json" "encoding" "field" "headers"
                           "X-Header" "schema"])))
    (is (= {"type" "string"}
           (get-in parsed ["paths" "/thing" "post" "responses" "200"
                           "headers" "X-Rate" "schema"])))
    (is (= {"$ref" "#/missing"}
           (get-in parsed ["paths" "/thing" "post" "responses" "200"
                           "headers" "X-Ext" "x-extra"])))))

(deftest unresolved-ref-test
  (is (thrown? Exception
               (parse-map {"schema" {"$ref" "#/components/schemas/Missing"}}))))
