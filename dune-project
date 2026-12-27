(lang dune 3.18)
(name ppx_subliner)
(version "0.3.0")

(generate_opam_files true)

(source (github bn-d/ppx_subliner))
(license MIT)
(authors "Boning <me@boni.ng>")
(maintainers "Boning <me@boni.ng>")
(documentation "https://boni.ng/ppx_subliner/ppx_subliner/index.html")

(package
 (name ppx_subliner)
 (maintenance_intent "(latest)")
 (synopsis "[@@deriving subliner] and [%%subliner] for Cmdliner")
 (description "[@@deriving] plugin to generate Cmdliner terms and sub-command \
 groups and ppx rewriter to generate Cmdliner evaluations.")
 (depends
  (ocaml (>= 4.08))
  (ppxlib (>= 0.10.0))
  (cmdliner (>= 1.1.0))
  (ppx_make (>= 0.4.0))
  (alcotest :with-test)
  (ppx_deriving_cmdliner :with-test)
  (ppx_show :with-test)
  (bisect_ppx :with-test)))
