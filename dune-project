(lang dune 3.12)

(name serde)

(version 0.1.0)

(generate_opam_files true)

(source
 (github andyyu-io/ocaml-serde))

(authors "Leandro Ostera <leandro@abstractmachines.dev>")

(maintainers "Andy Yu")

(license "MIT")

(package
 (name serde)
 (synopsis "A serialization framework for OCaml")
 (description "Serde is a serialization framework for OCaml that runs on the principle of maximum efficiency and user ergonomics while maintaining format flexibility.")
 (depends
   (ocaml (>= "5.1.1"))
   dune))

(package
 (name serde_derive)
 (synopsis "Derive-macros for the Serde serialization framework")
 (description "These macros help derive serializers and deserializers for your existing types and provide all the functionality you expect to plug in different data-formats.")
 (depends
   (ocaml (>= "5.1.1"))
   (ppxlib (>= "0.35.0"))
   (serde (= :version))
   dune))

(package
 (name serde_yojson)
 (synopsis "JSON format support for Serde, using Yojson")
 (depends
   (ocaml (>= "5.1.1"))
   (serde (= :version))
   (yojson (>= "3.0.0"))
   dune))

(package
 (name serde_sexp)
 (synopsis "S-expression format support for Serde")
 (depends
   (ocaml (>= "5.1.1"))
   (ppx_sexp_conv :with-test)
   (serde (= :version))
   (sexplib :with-test)
   sexplib0
   dune))
