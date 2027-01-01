(ns flaunt.test-ref-siblings
  (:require [clojure.test :refer [deftest is]]
            [flaunt.test-helpers :refer [parse-map]]))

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
