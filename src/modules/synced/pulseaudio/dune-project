(lang dune 3.23)
(version 0.1.6)
(name pulseaudio)
(source (github savonet/ocaml-pulseaudio))
(license LGPL-2.1-only)
(authors "The Savonet Team <contact@liquidsoap.info>")
(maintainers "The Savonet Team <contact@liquidsoap.info>")

(generate_opam_files true)
(subst disabled)
(use_standard_c_and_cxx_flags false)

(package
 (name pulseaudio)
 (synopsis "Bindings to Pulseaudio client library")
 (allow_empty)
 (depends
  (ocaml (>= 4.14))
  conf-pulseaudio
  conf-pkg-config
  dune-configurator)
)
