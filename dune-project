(lang dune 3.25)

(name ocaml-utils)

(generate_opam_files true)

(source
 (github louis-leblondolive/ocaml-utils))

(authors "Louis LEBLOND-OLIVE <louis.leblond-olive@student-cs.fr>")

(maintainers "Louis LEBLOND-OLIVE <louis.leblond-olive@student-cs.fr>")

(license MIT)

(package
 (name ocaml-utils)
 (synopsis "Utility data structures for OCaml")
 (description
  "Reusable data structures (union-find, heap, ...) with interfaces and tests.")
 (depends
  (ocaml
   (>= 4.14))
  (alcotest :with-test)
  (ocamlformat :with-dev-setup))
 (tags
  (data-structures algorithms)))
