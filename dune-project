(lang dune 3.17)
(name itf-ocaml)
(version 0.2.1)
(generate_opam_files true)

(package
 (name itf-ocaml)
 (synopsis "ITF trace reader and writer for OCaml")
 (description
  "A dependency-free OCaml library for reading and writing ITF traces in both directions.")
 (depends (ocaml (>= 5.3)) dune (odoc :with-doc))
 (authors "Phill Clarke <phill@mimosadev.org>")
 (maintainers "Phill Clarke <phill@mimosadev.org>")
 (license "AGPL-3.0-or-later")
 (homepage "https://github.com/Mimosa-Grove/itf-ocaml")
 (bug_reports "https://github.com/Mimosa-Grove/itf-ocaml/issues"))
