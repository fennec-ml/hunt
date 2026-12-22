(lang dune 3.17)

(name hunt)

(generate_opam_files true)

(source
 (github fennec-ml/hunt))

(authors "Anonyfox")

(maintainers "Anonyfox")

(license MIT)

(package
 (name hunt)
 (synopsis "All the testing an OCaml project needs, in one package")
 (depends
  (ocaml
   (>= 5.2))
  ppxlib))
