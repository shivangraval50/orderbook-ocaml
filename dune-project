(lang dune 3.0)

(name orderbook)

(generate_opam_files true)

(source
 (github shivangraval50/orderbook-ocaml))

(authors "Shivang Raval")

(maintainers "Shivang Raval")

(license MIT)

(package
 (name orderbook)
 (allow_empty)
 (synopsis "A price-time-priority limit order book and matching engine in OCaml")
 (description
  "A limit order book with a price-time priority matching engine, supporting limit, market, and cancel orders plus immediate-or-cancel (IOC) and fill-or-kill (FOK) semantics. Includes property-based tests, microbenchmarks, and an Eio-based networked TCP gateway.")
 (depends
  (ocaml
   (>= 5.1))
  dune
  (alcotest :with-test)
  (qcheck :with-test)
  (qcheck-alcotest :with-test)
  (ppx_expect :with-test)
  (eio :with-test)
  (eio_main :with-test)))
