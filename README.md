# flaunt

[![License: MIT](https://img.shields.io/badge/license-MIT-blue.svg?style=flat)](https://choosealicense.com/licenses/mit/)
[![bb compatible](https://raw.githubusercontent.com/babashka/babashka/master/logo/badge.svg)](https://book.babashka.org#badges)

A simple pure Clojure OpenAPI 3+ parser which resolves all OpenAPI references into a fully inlined Clojure map.

## Requirements

- Babashka or the Clojure JVM runtime, latest recommended

## Usage

Add this to your `bb.edn` or `deps.edn`:

```edn
{:deps {io.github.lispyclouds/flaunt {:git/sha "COMMIT SHA"}}}
```

Sample babashka usage:

```console
bb -Sdeps '{:deps {io.github.lispyclouds/flaunt {:git/sha "COMMIT SHA"}}}' -e "(require '[flaunt.v3 :as v3]) (v3/parse (slurp \"test/api.yaml\"))"
```

## API

This lib only has _one_ public fn: `flaunt.v3/parse`.

`parse` accepts a YAML/JSON string or an input stream and returns a fully resolved, inlined Clojure map:

```clojure
(require '[clojure.java.io :as io]
         '[flaunt.v3 :as v3])

(v3/parse (slurp "api.yaml"))
(v3/parse (io/input-stream "api.yaml"))
(v3/parse "openapi: 3.1.0\ninfo:\n  title: t\n  version: '1'\n")
```

An optional `base-uri` string or `java.net.URI` can be passed to resolve relative references:

```clojure
(v3/parse (slurp "api.yaml") "file:///path/to/api.yaml")
```

## Behavior

- Parses YAML and JSON documents.
- Resolves local, external file, and HTTP(S) refs, including chained refs, JSON Pointers, and anchors.
- Returns plain Clojure data only: maps, vectors, sets, and scalars.
- Circular references resolve to finite data with a `$ref` marker at each cycle back-edge.
- Supports OpenAPI `3.0.x`, `3.1.x`, and `3.2.x`; unsupported or malformed versions throw `ExceptionInfo`.
- Leaves specification extensions and literal example/value data untouched.
- Applies version-aware sibling semantics and object-type-aware traversal.

## License

Copyright © 2027- Rahul De.

Distributed under the MIT License. See LICENSE.
