(ns flaunt.test-circular-refs
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [flaunt.test-helpers :refer [parse-map]]
            [flaunt.v3 :as v3])
  (:import [java.io File]
           [java.nio.file Path]))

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
                "properties" {"next" {"$ref" "#/components/schemas/Ref"}}}
               (get-in parsed ["components" "schemas" "Ref"])))))))

(deftest external-cycle-marker-test
  (let [dir (Path/.toFile (java.nio.file.Files/createTempDirectory
                           "flaunt-cycle-marker"
                           (make-array java.nio.file.attribute.FileAttribute 0)))
        shared (io/file dir "shared.yaml")]

    (testing "external local refs point back into the parsed result"
      (spit shared (str "components:\n"
                        "  schemas:\n"
                        "    Node:\n"
                        "      type: object\n"
                        "      properties:\n"
                        "        next:\n"
                        "          $ref: '#/components/schemas/Node'\n"))
      (let [source (str "openapi: 3.1.0\n"
                        "components:\n"
                        "  schemas:\n"
                        "    Other:\n"
                        "      type: integer\n"
                        "    Ref:\n"
                        "      $ref: '" (File/.getAbsolutePath shared)
                        "#/components/schemas/Node'\n")
            parsed (v3/parse source)]
        (is (= {"type" "object"
                "properties" {"next" {"$ref" "#/components/schemas/Ref"}}}
               (get-in parsed ["components" "schemas" "Ref"])))))

    (testing "markers escape JSON Pointer tokens"
      (spit shared (str "components:\n"
                        "  schemas:\n"
                        "    Node:\n"
                        "      type: object\n"
                        "      properties:\n"
                        "        next:\n"
                        "          $ref: 'shared.yaml#/components/schemas/Node'\n"))
      (let [source (str "openapi: 3.1.0\n"
                        "paths:\n"
                        "  /thing:\n"
                        "    get:\n"
                        "      responses:\n"
                        "        '200':\n"
                        "          description: ok\n"
                        "          content:\n"
                        "            application/json:\n"
                        "              schema:\n"
                        "                $ref: '" (File/.getAbsolutePath shared)
                        "#/components/schemas/Node'\n")
            parsed (v3/parse source)]
        (is (= "#/paths/~1thing/get/responses/200/content/application~1json/schema"
               (get-in parsed ["paths" "/thing" "get" "responses" "200"
                               "content" "application/json" "schema"
                               "properties" "next" "$ref"])))))

    (testing "markers follow a schema target wrapped by ref siblings"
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
                        "    Holder:\n"
                        "      $ref: '" (File/.getAbsolutePath shared)
                        "#/components/schemas/Node'\n"
                        "      description: holder\n")
            parsed (v3/parse source)]
        (is (= "#/components/schemas/Holder/allOf/0"
               (get-in parsed ["components" "schemas" "Holder" "allOf" 0
                               "properties" "next" "$ref"])))))))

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
