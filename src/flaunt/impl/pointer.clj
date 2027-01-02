(ns flaunt.impl.pointer
  "JSON Pointer and percent-decoding helpers."
  (:require [clojure.string :as str])
  (:import [java.net URLDecoder]))

(defn unescape-json-pointer-token
  "Unescapes a single JSON Pointer token (`~1` -> `/`, `~0` -> `~`)."
  [token]
  (-> token
      (str/replace "~1" "/")
      (str/replace "~0" "~")))

(defn percent-decode
  "Decodes percent-encoded URI components while preserving literal plus signs."
  [s]
  (if (str/includes? s "%")
    (URLDecoder/decode (str/replace s "+" "%2B") "UTF-8")
    s))

(defn pointer->segments
  "Splits a JSON Pointer (with or without a leading `#`) into segments."
  [pointer]
  (let [pointer (cond
                  (nil? pointer) ""
                  (str/starts-with? pointer "#") (subs pointer 1)
                  :else pointer)]
    (cond
      (= pointer "") []
      (= pointer "/") [""]
      (str/starts-with? pointer "/")
      (->> (subs pointer 1)
           (#(str/split % #"/" -1))
           (mapv (comp unescape-json-pointer-token percent-decode)))
      :else
      ;; Be lenient and accept a bare pointer without the leading slash.
      (->> (str/split pointer #"/" -1)
           (mapv (comp unescape-json-pointer-token percent-decode))))))

(defn segment->key
  "Finds the key in `m` corresponding to a JSON Pointer segment."
  [m segment]
  (let [segment (str segment)]
    (if (contains? m segment)
      segment
      (some (fn [k]
              (when (= (str k) segment)
                k))
            (keys m)))))

(defn locate-pointer
  "Resolves a JSON Pointer against `doc`, returning the node and traversed path."
  [doc pointer]
  (reduce
   (fn [{:keys [node path]} segment]
     (cond
       (map? node)
       (let [k (segment->key node segment)]
         (if (and (some? k) (contains? node k))
           {:node (get node k)
            :path (conj path k)}
           (throw (ex-info (str "JSON pointer segment not found: " segment)
                           {:type :unresolved-ref
                            :pointer pointer
                            :segment segment}))))

       (sequential? node)
       (let [idx (try
                   (Long/parseLong (str segment))
                   (catch Exception _
                     (throw (ex-info (str "Invalid array index in JSON pointer: " segment)
                                     {:type :unresolved-ref
                                      :pointer pointer
                                      :segment segment}))))]
         (if (and (<= 0 idx) (< idx (count node)))
           {:node (nth node idx)
            :path (conj path idx)}
           (throw (ex-info (str "JSON pointer array index out of bounds: " segment)
                           {:type :unresolved-ref
                            :pointer pointer
                            :segment segment}))))

       :else
       (throw (ex-info (str "Cannot traverse into non-collection at pointer segment: " segment)
                       {:type :unresolved-ref
                        :pointer pointer
                        :segment segment}))))
   {:node doc :path []}
   (pointer->segments pointer)))
