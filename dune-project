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
 (synopsis "Every kind of test, from one function to a real browser, without waiting")
 (description
  "One package tests everything an OCaml project has: inline tests, properties, golden files, HTTP, a real browser and whole programs, with one setup, one command and one kind of report. A failure shows both sides, the line and every step that led there. Browser tests need no driver and take less than half the time of Playwright. HTTP, browser and system tests start your program themselves, in whatever language it is written. A release build drops every test.")
 (tags
  (test testing inline-tests property-based-testing browser-testing e2e http golden snapshot))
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
   (>= 0.90))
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
