(lang dune 3.17)

(name hunt)

(generate_opam_files true)

(source
 (github fennec-ml/hunt))

(authors "Anonyfox")

(maintainers "Anonyfox")

(license MIT)

(documentation https://ocaml.org/p/hunt/latest/doc)

(package
 (name hunt)
 (synopsis "All the testing an OCaml project needs, in one package")
 (description
  "Unit, property, golden, HTTP, browser and system tests with one setup and one command. Inline tests sit beside the code and show both sides of a failed comparison; HTTP and browser tests run against your own program, started for them; a release build drops them all.")
 (tags
  (test inline-tests property-based-testing browser http golden))
 (depends
  (ocaml
   (>= 5.2))
  (base64
   (>= 3.5.0))
  (digestif
   (>= 1.3.0))
  (domain-name
   (>= 0.4.1))
  (eio
   (>= 1.2))
  (eio_main
   (>= 1.2))
  (mirage-crypto-rng
   (>= 1.2.0))
  (ppxlib
   (>= 0.36.0))
  (ptime
   (and
    (>= 1.2.0)
    :with-test))
  (qcheck-core
   (>= 0.25))
  (re
   (>= 1.11.0))
  (tls
   (>= 2.0.1))
  (tls-eio
   (>= 2.0.1))
  (x509
   (and
    (>= 1.0.6)
    :with-test))
  (yojson
   (>= 2.1.0))))
