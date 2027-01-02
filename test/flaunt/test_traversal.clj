(ns flaunt.test-traversal
  (:require [clojure.test :refer [deftest is testing]]
            [flaunt.test-helpers :refer [parse-map]]))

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

(deftest oas-3-2-path-item-operations-test
  (let [parsed (parse-map
                {"openapi" "3.2.0"
                 "components" {"schemas" {"Value" {"type" "string"}}}
                 "paths"
                 {"/thing"
                  {"query"
                   {"responses"
                    {"200"
                     {"description" "query"
                      "content"
                      {"application/json"
                       {"schema" {"$ref" "#/components/schemas/Value"}}}}}}
                   "additionalOperations"
                   {"COPY"
                    {"responses"
                     {"200"
                      {"description" "copy"
                       "content"
                       {"application/json"
                        {"schema" {"$ref" "#/components/schemas/Value"}}}}}}}}}})]
    (is (= "string"
           (get-in parsed ["paths" "/thing" "query" "responses" "200"
                           "content" "application/json" "schema" "type"])))
    (is (= "string"
           (get-in parsed ["paths" "/thing" "additionalOperations" "COPY"
                           "responses" "200" "content" "application/json"
                           "schema" "type"])))))

(deftest oas-3-2-media-type-fields-test
  (let [value-ref {"$ref" "#/components/schemas/Value"}
        header-ref {"$ref" "#/components/headers/Extra"}
        parsed (parse-map
                {"openapi" "3.2.0"
                 "components"
                 {"schemas" {"Value" {"type" "string"}}
                  "headers" {"Extra" {"schema" {"type" "integer"}}}
                  "mediaTypes"
                  {"WithItemSchema" {"itemSchema" value-ref}
                   "WithEncoding"
                   {"encoding"
                    {"field" {"headers" {"X-Header" header-ref}}
                     "nested"
                     {"encoding"
                      {"deep" {"headers" {"X-Deep" header-ref}}}}
                     "nestedPrefix"
                     {"prefixEncoding"
                      [{"headers" {"X-DeepPrefix" header-ref}}]}
                     "nestedItem"
                     {"itemEncoding"
                      {"headers" {"X-DeepItem" header-ref}}}}}
                   "WithPrefix"
                   {"prefixEncoding" [{"headers" {"X-Prefix" header-ref}}]}
                   "WithItem"
                   {"itemEncoding" {"headers" {"X-Item" header-ref}}}}}})
        media-types (get-in parsed ["components" "mediaTypes"])]
    (is (= {"type" "string"}
           (get-in media-types ["WithItemSchema" "itemSchema"])))
    (is (= "integer"
           (get-in media-types ["WithEncoding" "encoding" "field" "headers"
                                "X-Header" "schema" "type"])))
    (is (= "integer"
           (get-in media-types ["WithEncoding" "encoding" "nested"
                                "encoding" "deep" "headers" "X-Deep"
                                "schema" "type"])))
    (is (= "integer"
           (get-in media-types ["WithEncoding" "encoding" "nestedPrefix"
                                "prefixEncoding" 0 "headers"
                                "X-DeepPrefix" "schema" "type"])))
    (is (= "integer"
           (get-in media-types ["WithEncoding" "encoding" "nestedItem"
                                "itemEncoding" "headers" "X-DeepItem"
                                "schema" "type"])))
    (is (= "integer"
           (get-in media-types ["WithPrefix" "prefixEncoding" 0 "headers"
                                "X-Prefix" "schema" "type"])))
    (is (= "integer"
           (get-in media-types ["WithItem" "itemEncoding" "headers"
                                "X-Item" "schema" "type"])))))

(deftest oas-3-2-media-type-ref-test
  (let [parsed (parse-map
                {"openapi" "3.2.0"
                 "components"
                 {"schemas" {"Value" {"type" "string"}}
                  "mediaTypes"
                  {"Json" {"schema" {"$ref" "#/components/schemas/Value"}}
                   "Alias" {"$ref" "#/components/mediaTypes/Json"}}}
                 "paths"
                 {"/thing"
                  {"get"
                   {"responses"
                    {"200"
                     {"description" "ok"
                      "content"
                      {"application/json"
                       {"$ref" "#/components/mediaTypes/Alias"}}}}}}}})]
    (is (= {"schema" {"type" "string"}}
           (get-in parsed ["components" "mediaTypes" "Json"])))
    (is (= {"schema" {"type" "string"}}
           (get-in parsed ["components" "mediaTypes" "Alias"])))
    (is (= {"schema" {"type" "string"}}
           (get-in parsed ["paths" "/thing" "get" "responses" "200"
                           "content" "application/json"])))))
