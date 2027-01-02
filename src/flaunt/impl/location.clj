(ns flaunt.impl.location
  "Reference document location normalization and resolution."
  (:require [clojure.string :as str]
            [flaunt.impl.pointer :as pointer])
  (:import [java.io File]
           [java.net URI]))

(defn http-url?
  [s]
  (and (string? s) (re-find #"(?i)^https?://" s)))

(defn file-url?
  [s]
  (and (string? s) (re-find #"(?i)^file:" s)))

(defn allowed-target?
  "Returns true when resolving `target-location` from `base-location` is allowed."
  [base-location target-location]
  (or (not (http-url? base-location))
      (http-url? target-location)))

(defn url->file
  "Converts a file URL or path string into a `File`."
  [^String url]
  (try
    (File. (URI. url))
    (catch Exception _
      (let [path (str/replace-first url #"(?i)^file:(//)?" "")]
        (File. ^String (pointer/percent-decode path))))))

(defn normalize-file-path
  "Returns a canonical absolute path, falling back to the absolute path."
  [^String path]
  (let [f (File. path)]
    (try
      (File/.getCanonicalPath f)
      (catch Exception _
        (File/.getAbsolutePath f)))))

(defn- directory-path?
  [path]
  (or (str/ends-with? path "/")
      (str/ends-with? path File/separator)))

(defn- normalize-base-file-path
  "Normalizes a base file path while preserving directory suffixes."
  [path original]
  (let [normalized (normalize-file-path path)]
    (if (and (directory-path? original)
             (not (directory-path? normalized)))
      (str normalized File/separator)
      normalized)))

(defn- resolve-file-part
  "Resolves a file reference against a base location."
  [base-location doc-part]
  (let [path (pointer/percent-decode doc-part)
        f (File. ^String path)]
    (cond
      (File/.isAbsolute f)
      (normalize-file-path path)

      base-location
      (let [base-file (File. ^String base-location)
            base-dir (if (or (File/.isDirectory base-file)
                             (directory-path? base-location))
                       base-file
                       (File/.getParentFile base-file))]
        (if base-dir
          (normalize-file-path (str base-dir File/separator path))
          (normalize-file-path path)))

      :else
      (normalize-file-path path))))

(defn- resolve-http-part
  "Resolves a relative HTTP reference against a base URL."
  [base-location ^String doc-part]
  (if (and base-location (http-url? base-location))
    (URI/.toString (URI/.resolve (URI. ^String base-location) doc-part))
    doc-part))

(defn resolve-doc-location
  "Resolves the document part of a reference against the current location."
  [base-location doc-part]
  (cond
    (or (nil? doc-part) (= "" doc-part)) base-location
    (http-url? doc-part) doc-part
    (file-url? doc-part) (normalize-file-path (str (url->file doc-part)))
    (and base-location (http-url? base-location)) (resolve-http-part base-location doc-part)
    :else (resolve-file-part base-location doc-part)))

(defn normalize-base-location
  "Normalizes a public base URI into an internal document location."
  [base-uri]
  (cond
    (nil? base-uri)
    nil

    (instance? URI base-uri)
    (normalize-base-location (str base-uri))

    (string? base-uri)
    (cond
      (str/blank? base-uri)
      (throw (ex-info "Base URI must not be blank"
                      {:type :invalid-base-uri
                       :base-uri base-uri}))

      (http-url? base-uri)
      base-uri

      (file-url? base-uri)
      (normalize-base-file-path (str (url->file base-uri)) base-uri)

      :else
      (normalize-base-file-path base-uri base-uri))

    :else
    (throw (ex-info (str "Unsupported base URI type: " (type base-uri))
                    {:type :invalid-base-uri
                     :base-uri base-uri
                     :base-uri-type (type base-uri)}))))
