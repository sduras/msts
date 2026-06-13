(lang dune 3.17)
(name msts)
(generate_opam_files true)

(package
 (name msts)
 (synopsis "Geocentric lunar ephemeris library")
 (description
  "Dependency-free OCaml library that computes the Moon's geocentric ecliptic
   position and phase information from a Unix timestamp. Implements the
   Schlyter Keplerian algorithm with empirical perturbation corrections.
   Valid over 1900-01-01 through 2100-12-31.")
 (license ISC)
 (authors "Sergiy Duras <sergiy@duras.org>")
 (maintainers "Sergiy Duras <sergiy@duras.org>")
 (homepage "https://codeberg.org/duras/msts")
 (source (github sduras/msts))
 (bug_reports "https://codeberg.org/duras/msts/issues")
 (depends
  (ocaml (>= 4.14))))
