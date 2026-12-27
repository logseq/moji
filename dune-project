(lang dune 3.20)
(using melange 1.0)
(name moji)
(generate_opam_files true)
(source (github logseq/moji))
(maintainers "Logseq contributors")
(authors "Logseq contributors")
(package
 (name moji)
 (synopsis "Unicode 17 text with typed coordinates for native OCaml")
 (depends (ocaml (>= 5.5))))
(package
 (name moji-melange)
 (synopsis "Unicode 17 text with typed coordinates for Melange")
 (depends
  (ocaml (>= 5.5))
  (melange (>= 7.0.0))))
