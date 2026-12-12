(lang dune 3.16)

(name orderfill)

(version 1.0.0)

(generate_opam_files true)

(source
 (github orderfill/orderfill-ocaml))

(homepage "https://orderfill.trade")

(documentation "https://docs.orderfill.trade/sdks/ocaml")

(authors "OrderFill")

(maintainers "OrderFill <support@orderfill.trade>")

(license "LicenseRef-PolyForm-Shield-1.0.0")

(package
 (name orderfill)
 (synopsis "OrderFill: trade your own MetaTrader account from anywhere, by canonical symbol name")
 (description
  "A client for the OrderFill API: connect a MetaTrader account, place and manage orders, and follow live prices, positions and fills. Built on Eio for OCaml 5.")
 (depends
  (ocaml
   (>= 5.1))
  (eio
   (>= 1.0))
  (eio_main
   (>= 1.0))
  (tls-eio
   (>= 2.0.0))
  (ca-certs
   (>= 1.0.0))
  (mirage-crypto-rng
   (>= 2.0.0))
  domain-name
  (yojson
   (>= 2.0))
  (ppx_yojson_conv
   (>= v0.16))
  digestif
  base64
  (alcotest
   (and
    :with-test
    (>= 1.7.0)))))
