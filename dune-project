(lang dune 3.0)
(name PBPK)
(generate_opam_files true)

(package
 (name PBPK)
 (synopsis "PBPK model")
 (maintainers "aa2936@cornell.edu")
 (authors
  "Amanda Harmon"
  "Ally Aggarwal"
  "Elaine Dong"
  "Shannon Aileen Jackman"
  "Julia Vizza")
 (homepage "https://github.com/allyagg/cs3110-project")
 (bug_reports "https://github.com/allyagg/cs3110-project/issues")
 (allow_empty)
 (depends
  (ocaml (>= 5.0))
  dune
  csv
  (ounit2 :with-test)
  batteries
  lwt
  lwt_ppx
  (js_of_ocaml (= 6.2.0))
  (js_of_ocaml-compiler (= 6.2.0))
  (js_of_ocaml-ppx (= 6.2.0))
  (js_of_ocaml-lwt (= 6.2.0))))
