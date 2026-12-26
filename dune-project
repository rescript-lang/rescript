(lang dune 3.17)

(name rescript)

(generate_opam_files true)

(license LGPL-3.0-or-later)

(authors "Hongbo Zhang <bobzhang1988@gmail.com>")

(maintainers "Hongbo Zhang <bobzhang1988@gmail.com>" "Cristiano Calcagno")

(homepage "https://github.com/rescript-lang/rescript-compiler")

(bug_reports "https://github.com/rescript-lang/rescript-compiler/issues")

(package
 (name rescript-syntax)
 (synopsis "ReScript syntax: parsetree, printer and parser")
 (description
  "The ReScript parsetree (rescript-syntax.ast), a printer from parsetree to ReScript source (rescript-syntax.printer), and the ReScript parser (rescript-syntax.parser). They depend only on the OCaml standard library.")
 ; The parsetree is derived from OCaml's and stays LGPL; printer and parser
 ; are MIT.
 (license "LGPL-3.0-or-later AND MIT")
 (depends
  (ocaml
   (>= 4.14.0))
  (dune
   (>= 3.17))
  (odoc :with-doc)))

(package
 (name rescript)
 (synopsis "ReScript compiler")
 (depends
  (ocaml
   (>= 5.0.0))
  dune
  rescript-syntax
  (ppxlib
   (>= 0.38.0))
  (ppx_deriving
   (and :build (= 6.2.0)))
  (ppx_gen_rec :build)
  (wtf8
   (= 1.0.2))
  (ocamlformat
   (and :with-test (= 0.29.0)))
  (yojson
   (= 3.0.0))
  (spawn
   (= v0.17.0))
  (cmdliner
   (= 2.1.1))
  (luv
   (= 0.5.14+rescript.1))
  ; Linked into the build system through luv.
  (ctypes
   (= 0.24.0))
  (integers
   (= 0.8.0))
  (stdlib-shims
   (= 0.3.0))
  (re
   (= 1.14.0))
  (ounit2
   (and :with-test (= 2.2.7)))
  (odoc :with-doc)
  (ocaml-lsp-server
   (and :with-dev-setup (>= 1.23.0)))
  (js_of_ocaml
   (and
    (<> :os "win32")
    :with-test
    (= 6.5.0)))
  (wasm_of_ocaml-compiler
   (and
    (<> :os "win32")
    :with-test
    (= 6.5.0)))
  ; make dead-code
  (reanalyze
   (and
    (<> :os "win32")
    :with-test
    (= 2.27.0)))))

(package
 (name analysis)
 (synopsis "ReScript Analysis")
 (depends
  (ocaml
   (>= 5.0.0))
  rescript-syntax
  (odoc :with-doc)
  (lsp
   (= 1.28.1))
  ; Linked into the binaries through lsp.
  (jsonrpc
   (= 1.28.1))
  (uutf
   (= 1.0.4))
  ; v0.17.0 needs OCaml 5.1; the OCaml 5.0 CI job gets v0.16.0.
  (ppx_yojson_conv_lib
   (and
    (>= v0.16.0)
    (<= v0.17.0)))
  (yojson
    (= 3.0.0))))

(package
 (name tools)
 (synopsis "ReScript Tools")
 (depends
  (ocaml
   (>= 5.0.0))
  (cmarkit
   (= 0.4.0))
  analysis
  (yojson
    (= 3.0.0))
  (odoc :with-doc)))

(package
 (name rescript-language-server)
 (synopsis "ReScript LSP")
 (depends
 (ocaml
  (>= 5.0.0))
 (lsp
  (>= 1.22.0))
 (luv
  (= 0.5.14+rescript.1))
 (integers
  (= 0.8.0))
 analysis
 dune
 ppx_deriving_yojson
 (ppx_expect
  (and :with-test (= v0.17.3)))))
