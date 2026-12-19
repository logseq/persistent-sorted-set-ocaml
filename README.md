# Persistent Sorted Set OCaml

An OCaml port of Logseq's persistent sorted set implementation.

The library provides a persistent ordered set data structure intended for DataScript-style indexes, where ordered iteration, range access, and immutable updates are core operations.

## Goals

- Preserve the behavior expected by the ClojureScript persistent sorted set implementation.
- Provide a small OCaml API that can be used from native OCaml and js_of_ocaml.
- Keep the implementation readable and predictable for DataScript index workloads.

## Development

### Toolchain

This repository is built and tested with the fixed Logseq OCaml toolchain:

- OCaml 5.5.2 (`ocamlc` and `ocamlopt`)
- opam CLI 2.6.1
- Dune 3.24.2
- Melange 7.0.1-55
- js_of_ocaml 6.5.0
- js_of_ocaml-compiler 6.5.0 (companion of js_of_ocaml)

Node.js is used for the js_of_ocaml and Melange smoke tests.

These versions are pinned as a set. Do not upgrade any of them independently.
Changing the toolchain requires explicit coordinated approval across the
affected Logseq OCaml repositories; after approval, refresh the repository's
lockfiles, CI lanes and caches, this documentation, and rerun the tests.

Concrete setup and check from a fresh checkout:

```sh
opam --version # must print 2.6.1
opam switch create . --no-install --yes \
  --packages=ocaml-base-compiler.5.5.2,dune.3.24.2,melange.7.0.1-55,js_of_ocaml.6.5.0,js_of_ocaml-compiler.6.5.0
opam install . --deps-only --with-test -y
bash script/check_toolchain.sh
```

The switch invariant holds the exact compiler and build tools, so subsequent
opam installs cannot float Dune or the JavaScript backends. The check script
verifies the installed tool and package versions. CI runs the same check after
dependency installation and before builds.

Common commands:

```sh
opam exec -- dune build
opam exec -- dune runtest
```

Benchmark and upstream comparison helpers live in `script/`:

```sh
bash script/benchmark_vs_cljs.sh
bash script/diff_upstream_tests.sh
```

## Repository Layout

- `lib/`: library implementation and interface
- `test/`: native and js_of_ocaml tests
- `bench/`: benchmark entry points
- `script/`: benchmark and upstream comparison helpers
- `docs/`: performance notes

## Credits

This project is an OCaml port of Logseq's ClojureScript persistent sorted set work.

Primary credit goes to the upstream ClojureScript repository:

- https://github.com/logseq/persistent-sorted-set

The OCaml implementation is written independently, with upstream behavior used as the compatibility reference.
