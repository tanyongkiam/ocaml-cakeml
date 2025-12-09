(lang dune 3.0)
(name cakeml)
(version 0.1.0)

(generate_opam_files true)

(source (github cakeml/cakeml))
(license MIT)
(authors "CakeML Team" "OCaml Translation by Claude")
(maintainers "cakeml@example.com")

(package
 (name cakeml)
 (synopsis "OCaml translation of the CakeML verified compiler backend")
 (description "A faithful translation of the CakeML compiler backend from HOL4 logical definitions to executable OCaml code")
 (depends
  (ocaml (>= 4.14))
  dune))
