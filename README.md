# flaunt

[![License: MIT](https://img.shields.io/badge/license-MIT-blue.svg?style=flat)](https://choosealicense.com/licenses/mit/)
[![bb compatible](https://raw.githubusercontent.com/babashka/babashka/master/logo/badge.svg)](https://book.babashka.org#badges)
[![](https://github.com/lispyclouds/flaunt/workflows/Tests/badge.svg)](https://github.com/lispyclouds/flaunt/actions?query=workflow%3ATests)

A simple pure Clojure OpenAPI 3+ loader which resolves all OpenAPI references into a fully inlined Clojure map.

## Rationale

- It is a simple, lightweight library that does the minimum work of resolving refs and producing pure, complete data which can be processed by idiomatic Clojure machinery.
- It does not use any unnecessary abstractions to allow for clojure's idiomatic consumption.
- It does not do spec validations, there are already plenty of tools for that. It only guards what is needed for parsing and ref resolution, such as supported OpenAPI versions.
- Unlike other OpenAPI libraries, it has no extra Java dependencies, is minimal, and is data in / data out. This makes it Babashka compatible and means it should rarely have breaking changes.

## Requirements

Babashka or JVM Clojure, latest recommended

## Usage

Add this to your `bb.edn` or `deps.edn`:

```edn
{:deps {io.github.lispyclouds/flaunt {:git/sha "COMMIT SHA"}}}
```

In bb:

```console
bb -Sdeps '{:deps {io.github.lispyclouds/flaunt {:git/sha "COMMIT SHA"}}}' -e "(require '[flaunt.v3 :as v3]) (v3/load (slurp \"test/api.yaml\"))"
```

## API

This lib only has _one_ public fn: `flaunt.v3/load`.

`load` accepts a YAML/JSON string or an input stream and returns a fully resolved, inlined Clojure map:

```clojure
(require '[clojure.java.io :as io]
         '[flaunt.v3 :as v3])

(v3/load (slurp "api.yaml"))
(v3/load (io/input-stream "api.yaml"))
(v3/load "openapi: 3.1.0\ninfo:\n  title: t\n  version: '1'\n")
```

An optional options map can be passed to resolve relative references. The `:base-uri` option accepts a string or `java.net.URI`:

```clojure
(v3/load (slurp "api.yaml") {:base-uri "file:///path/to/api.yaml"})
```

## Behavior

- Parses YAML and JSON documents.
- Resolves local, external file, and HTTP(S) refs, including chained refs, JSON Pointers, and anchors.
- Supports OpenAPI 3.2 `$self` and schema `$id`/`$anchor` resources with per-resource anchor scoping.
- Returns plain Clojure data only: maps, vectors, sets, and scalars.
- Circular references resolve to finite data with a local `$ref` marker at each cycle back-edge.
- Supports OpenAPI `3.0.x`, `3.1.x`, and `3.2.x`; unsupported or malformed versions throw `ExceptionInfo`.
- Leaves specification extensions and literal example/value data untouched.
- Applies version-aware sibling semantics and object-type-aware traversal.

## Benchmarks

Quick single-threaded parse benchmarks on Babashka v1.13.234 and JVM Clojure 1.12.8. Per-parse timings were measured with `System/nanoTime` after warmup and exclude process startup.

| Workload                                | Babashka median (mean / p95) |  JVM median (mean / p95) | JVM speedup |
| --------------------------------------- | ---------------------------: | -----------------------: | ----------: |
| `test/api.yaml` (23 KB)                 |        4.20 ms (4.40 / 5.53) |    3.62 ms (4.35 / 7.64) |       1.16x |
| `test/api.json` (26 KB)                 |        3.36 ms (3.49 / 4.31) |    2.27 ms (2.39 / 2.89) |       1.48x |
| `test/bob.yaml` (43 KB)                 |        7.57 ms (7.85 / 9.92) |    4.53 ms (5.07 / 7.03) |       1.67x |
| Synthetic JSON: 250 schemas + 250 paths |     42.25 ms (42.24 / 45.93) | 17.26 ms (17.36 / 18.51) |       2.45x |

Setup: `api.yaml` and `api.json` used 50 warmup with 200 measured runs; `bob.yaml` used 30 warmup with 100 measured runs; the synthetic document used 20 warmup with 100 measured runs.

## License

Copyright © 2027- Rahul De.

Distributed under the MIT License. See LICENSE.
