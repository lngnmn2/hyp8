(lang dune 3.0)
(name hl_assistant)
(generate_opam_files true)
(source (github user/hl_assistant))
(package
 (name hl_assistant)
 (synopsis "Hyperliquid Trading Assistant CLI")
 (description "CLI and REPL for Hyperliquid trading")
 (depends
  (ocaml (>= 5.5.1))
  ctypes
  ctypes-foreign
  yojson
  zarith
  async
  core
  core_unix
  ppx_let
  ; BIP39 requires NFKD, which the standard library does not provide. Uunf
  ; implements normalization as a pure library and is ISC-licensed.
  uunf
  (alcotest :with-test)
  (qcheck :with-test)
  (qcheck-alcotest :with-test)
 )
)
