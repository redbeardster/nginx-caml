(lang dune 3.8)
(name gixy)
(version 1.0.0)

(package
 (name gixy)
 (synopsis "Static nginx configuration analyzer")
 (description "OCaml port of Yandex Gixy for static analysis of nginx configuration files")
 (authors "Your Name")
 (license MIT)
 (depends
  yojson
  cmdliner
  str
  unix))
