(lang dune 3.19)

(name ocad)

(generate_opam_files true)

(source
 (github sabjohnso/ocad))

(authors "Samuel B. Johnson <sabjohnso.dev@gmail.com>")

(maintainers "Samuel B. Johnson <sabjohnso.dev@gmail.com>")

(license LICENSE)

(documentation https://sabjohnso.github.io/ocad)

(package
 (name ocad)
 (synopsis "An assortment of facilities for two- and three-dimensional solid")
 (description "...")
 (depends ocaml dune re (alcotest :with-test))
 (tags
  (topics "CAD")))

; See the complete stanza docs at https://dune.readthedocs.io/en/stable/reference/dune-project/index.html
