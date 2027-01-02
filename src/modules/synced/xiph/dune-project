(lang dune 3.23)
(version 2.0.0)
(name ogg)
(source (github savonet/ocaml-xiph))
(license LGPL-2.1-only)
(authors "The Savonet Team <contact@liquidsoap.info>")
(maintainers "The Savonet Team <contact@liquidsoap.info>")

(generate_opam_files true)
(opam_file_location inside_opam_directory)
(subst disabled)
(use_standard_c_and_cxx_flags false)

(package
 (name ogg)
 (allow_empty)
 (synopsis "Ogg streams of audio")
 (depends
  conf-libogg
  conf-pkg-config
  (ocaml (>= 5.2))
  dune
  dune-configurator)
)

(package
 (name vorbis)
 (allow_empty)
 (synopsis "Vorbis in Ogg")
 (depends
  conf-libvorbis
  conf-pkg-config
  (ocaml (>= 5.2))
  dune
  dune-configurator
  (ogg (= :version)))
)

(package
 (name opus)
 (allow_empty)
 (synopsis "Opus in Ogg")
 (depends
  conf-libopus
  conf-pkg-config
  (ocaml (>= 5.2))
  dune
  dune-configurator
  (ogg (= :version)))
)

(package
 (name flac)
 (allow_empty)
 (synopsis "Native FLAC, and FLAC in Ogg")
 (depends
  conf-libflac
  conf-pkg-config
  (ocaml (>= 5.2))
  dune
  dune-configurator)
 (depopts
  (ogg (= :version)))
)
