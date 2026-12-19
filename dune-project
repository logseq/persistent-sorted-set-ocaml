(lang dune 3.17)
(using melange 0.1)

(name persistent_sorted_set_ocaml)
(generate_opam_files true)

(license MIT)
(maintainers "tiensonqin")
(authors "tiensonqin")

(package
 (name persistent_sorted_set_ocaml)
 (synopsis "OCaml port of persistent-sorted-set")
 (description "A persistent sorted set API ported from logseq/persistent-sorted-set.")
 (depends
  (ocaml (= 5.5.2))
  (dune (= 3.24.2))
  (melange (= 7.0.1-55))
  (js_of_ocaml-compiler (and :with-test (= 6.5.0)))
  (js_of_ocaml (and :with-test (= 6.5.0)))))
