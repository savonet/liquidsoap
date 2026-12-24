(lang dune 3.23)
(version 0.1.5)
(name dssi)
(source (github savonet/ocaml-dssi))
(license GPL-2.0-or-later)
(authors "The Savonet Team <contact@liquidsoap.info>")
(maintainers "The Savonet Team <contact@liquidsoap.info>")

(generate_opam_files true)
(subst disabled)
(use_standard_c_and_cxx_flags false)

(package
 (name dssi)
 (synopsis "Bindings for the DSSI API which provides audio synthesizers")
 (allow_empty)
 (depends
  conf-pkg-config
  dune-configurator
  (ocaml (>= 4.14))
  (ladspa (>= 0.2.1))
  conf-dssi)
)
