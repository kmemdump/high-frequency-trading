(lang dune 3.16)

(name hft)

(generate_opam_files false)

(package
 (name hft)
 (synopsis "OCaml HFT research simulator, market-making strategy, and capital planner")
 (depends ocaml dune core core_unix async ppx_jane))
