
(executable
 (name basic512)
 (modules basic512)
 (enabled_if
   (and
    (= %{context_name} "main")
    (= %{architecture} "amd64")
    (<> %{system} macosx)))
 (ocamlopt_flags
  (:standard -extension simd_beta (:include ocamlopt_flags512.sexp) ))
 (libraries simd_test_builtins stdlib_stable stdlib_upstream_compatible)
 (foreign_archives stubs512))

(rule
 (alias runtest)
 (enabled_if
   (and
    (= %{context_name} "main")
    (= %{architecture} "amd64")
    (<> %{system} macosx)))
 (deps avx512_available.exe basic512.exe)
 (action
  (with-outputs-to
   basic512.out
   (run bash -c "if ./avx512_available.exe; then ./basic512.exe; fi"))))

(rule
 (alias runtest)
 (enabled_if
   (and
    (= %{context_name} "main")
    (= %{architecture} "amd64")
    (<> %{system} macosx)))
 (action
  (diff empty.expected basic512.out)))

(executable
 (name basic512_u)
 (modules basic512_u)
 (enabled_if
   (and
    (= %{context_name} "main")
    (or
     (and
      (= %{architecture} "amd64")
      (<> %{system} macosx))
     (= %{architecture} "arm64"))))
 (ocamlopt_flags
  (:standard -extension simd_beta (:include ocamlopt_flags512.sexp) ))
 (libraries simd_test_builtins stdlib_stable stdlib_upstream_compatible)
 (foreign_archives stubs512))

(rule
 (alias runtest)
 (enabled_if
   (and
    (= %{context_name} "main")
    (= %{architecture} "amd64")
    (<> %{system} macosx)))
 (deps avx512_available.exe basic512_u.exe)
 (action
  (with-outputs-to
   basic512_u.out
   (run bash -c "if ./avx512_available.exe; then ./basic512_u.exe; fi"))))

(rule
 (alias runtest)
 (enabled_if
   (and
    (= %{context_name} "main")
    (= %{architecture} "arm64")))
 (action
  (with-outputs-to
   basic512_u.out
   (run ./basic512_u.exe))))

(rule
 (alias runtest)
 (enabled_if
   (and
    (= %{context_name} "main")
    (or
     (and
      (= %{architecture} "amd64")
      (<> %{system} macosx))
     (= %{architecture} "arm64"))))
 (action
  (diff empty.expected basic512_u.out)))

(executable
 (name callback512)
 (modules callback512)
 (enabled_if
   (and
    (= %{context_name} "main")
    (= %{architecture} "amd64")
    (<> %{system} macosx)))
 (ocamlopt_flags
  (:standard -extension simd_beta (:include ocamlopt_flags512.sexp) ))
 (libraries simd_test_builtins stdlib_stable stdlib_upstream_compatible)
 (foreign_archives stubs512))

(rule
 (alias runtest)
 (enabled_if
   (and
    (= %{context_name} "main")
    (= %{architecture} "amd64")
    (<> %{system} macosx)))
 (deps avx512_available.exe callback512.exe)
 (action
  (with-outputs-to
   callback512.out
   (run bash -c "if ./avx512_available.exe; then ./callback512.exe; fi"))))

(rule
 (alias runtest)
 (enabled_if
   (and
    (= %{context_name} "main")
    (= %{architecture} "amd64")
    (<> %{system} macosx)))
 (action
  (diff empty.expected callback512.out)))

(executable
 (name consts512)
 (modules consts512)
 (enabled_if
   (and
    (= %{context_name} "main")
    (= %{architecture} "amd64")
    (<> %{system} macosx)))
 (ocamlopt_flags
  (:standard -extension simd_beta (:include ocamlopt_flags512.sexp) ))
 (libraries simd_test_builtins stdlib_stable stdlib_upstream_compatible)
 (foreign_archives stubs512))

(rule
 (alias runtest)
 (enabled_if
   (and
    (= %{context_name} "main")
    (= %{architecture} "amd64")
    (<> %{system} macosx)))
 (deps avx512_available.exe consts512.exe)
 (action
  (with-outputs-to
   consts512.out
   (run bash -c "if ./avx512_available.exe; then ./consts512.exe; fi"))))

(rule
 (alias runtest)
 (enabled_if
   (and
    (= %{context_name} "main")
    (= %{architecture} "amd64")
    (<> %{system} macosx)))
 (action
  (diff empty.expected consts512.out)))

(executable
 (name arrays512)
 (modules arrays512)
 (enabled_if
   (and
    (= %{context_name} "main")
    (or
     (and
      (= %{architecture} "amd64")
      (<> %{system} macosx))
     (= %{architecture} "arm64"))))
 (ocamlopt_flags
  (:standard -extension simd_beta (:include ocamlopt_flags512.sexp) ))
 (libraries simd_test_builtins stdlib_stable stdlib_upstream_compatible)
 (foreign_archives stubs512))

(rule
 (alias runtest)
 (enabled_if
   (and
    (= %{context_name} "main")
    (= %{architecture} "amd64")
    (<> %{system} macosx)))
 (deps avx512_available.exe arrays512.exe)
 (action
  (with-outputs-to
   arrays512.out
   (run bash -c "if ./avx512_available.exe; then ./arrays512.exe; fi"))))

(rule
 (alias runtest)
 (enabled_if
   (and
    (= %{context_name} "main")
    (= %{architecture} "arm64")))
 (action
  (with-outputs-to
   arrays512.out
   (run ./arrays512.exe))))

(rule
 (alias runtest)
 (enabled_if
   (and
    (= %{context_name} "main")
    (or
     (and
      (= %{architecture} "amd64")
      (<> %{system} macosx))
     (= %{architecture} "arm64"))))
 (action
  (diff empty.expected arrays512.out)))

(executable
 (name arrays512_u)
 (modules arrays512_u)
 (enabled_if
   (and
    (= %{context_name} "main")
    (or
     (and
      (= %{architecture} "amd64")
      (<> %{system} macosx))
     (= %{architecture} "arm64"))))
 (ocamlopt_flags
  (:standard -extension simd_beta (:include ocamlopt_flags512.sexp) ))
 (libraries simd_test_builtins stdlib_stable stdlib_upstream_compatible)
 (foreign_archives stubs512))

(rule
 (alias runtest)
 (enabled_if
   (and
    (= %{context_name} "main")
    (= %{architecture} "amd64")
    (<> %{system} macosx)))
 (deps avx512_available.exe arrays512_u.exe)
 (action
  (with-outputs-to
   arrays512_u.out
   (run bash -c "if ./avx512_available.exe; then ./arrays512_u.exe; fi"))))

(rule
 (alias runtest)
 (enabled_if
   (and
    (= %{context_name} "main")
    (= %{architecture} "arm64")))
 (action
  (with-outputs-to
   arrays512_u.out
   (run ./arrays512_u.exe))))

(rule
 (alias runtest)
 (enabled_if
   (and
    (= %{context_name} "main")
    (or
     (and
      (= %{architecture} "amd64")
      (<> %{system} macosx))
     (= %{architecture} "arm64"))))
 (action
  (diff empty.expected arrays512_u.out)))

(executable
 (name arrays512_mask)
 (modules arrays512_mask)
 (enabled_if
   (and
    (= %{context_name} "main")
    (= %{architecture} "amd64")
    (<> %{system} macosx)))
 (ocamlopt_flags
  (:standard -extension simd_beta (:include ocamlopt_flags512.sexp) ))
 (libraries simd_test_builtins stdlib_stable stdlib_upstream_compatible)
 (foreign_archives stubs512))

(rule
 (alias runtest)
 (enabled_if
   (and
    (= %{context_name} "main")
    (= %{architecture} "amd64")
    (<> %{system} macosx)))
 (deps avx512_available.exe arrays512_mask.exe)
 (action
  (with-outputs-to
   arrays512_mask.out
   (run bash -c "if ./avx512_available.exe; then ./arrays512_mask.exe; fi"))))

(rule
 (alias runtest)
 (enabled_if
   (and
    (= %{context_name} "main")
    (= %{architecture} "amd64")
    (<> %{system} macosx)))
 (action
  (diff empty.expected arrays512_mask.out)))

(executable
 (name strings512_mask)
 (modules strings512_mask)
 (enabled_if
   (and
    (= %{context_name} "main")
    (= %{architecture} "amd64")
    (<> %{system} macosx)))
 (ocamlopt_flags
  (:standard -extension simd_beta (:include ocamlopt_flags512.sexp) ))
 (libraries simd_test_builtins stdlib_stable stdlib_upstream_compatible)
 (foreign_archives stubs512))

(rule
 (alias runtest)
 (enabled_if
   (and
    (= %{context_name} "main")
    (= %{architecture} "amd64")
    (<> %{system} macosx)))
 (deps avx512_available.exe strings512_mask.exe)
 (action
  (with-outputs-to
   strings512_mask.out
   (run bash -c "if ./avx512_available.exe; then ./strings512_mask.exe; fi"))))

(rule
 (alias runtest)
 (enabled_if
   (and
    (= %{context_name} "main")
    (= %{architecture} "amd64")
    (<> %{system} macosx)))
 (action
  (diff empty.expected strings512_mask.out)))

(executable
 (name extcall512_mask)
 (modules extcall512_mask)
 (enabled_if
   (and
    (= %{context_name} "main")
    (= %{architecture} "amd64")
    (<> %{system} macosx)))
 (ocamlopt_flags
  (:standard -extension simd_beta (:include ocamlopt_flags512.sexp) ))
 (libraries simd_test_builtins stdlib_stable stdlib_upstream_compatible)
 (foreign_archives stubs512))

(rule
 (alias runtest)
 (enabled_if
   (and
    (= %{context_name} "main")
    (= %{architecture} "amd64")
    (<> %{system} macosx)))
 (deps avx512_available.exe extcall512_mask.exe)
 (action
  (with-outputs-to
   extcall512_mask.out
   (run bash -c "if ./avx512_available.exe; then ./extcall512_mask.exe; fi"))))

(rule
 (alias runtest)
 (enabled_if
   (and
    (= %{context_name} "main")
    (= %{architecture} "amd64")
    (<> %{system} macosx)))
 (action
  (diff empty.expected extcall512_mask.out)))

(rule
 (alias runtest)
 (enabled_if
   (and
    (= %{context_name} "main")
    (= %{architecture} "amd64")
    (<> %{system} macosx)))
 (action
  (copy basic512.ml basic512_nodynlink.ml)))

(executable
 (name basic512_nodynlink)
 (modules basic512_nodynlink)
 (enabled_if
   (and
    (= %{context_name} "main")
    (= %{architecture} "amd64")
    (<> %{system} macosx)))
 (ocamlopt_flags
  (:standard -extension simd_beta (:include ocamlopt_flags512.sexp) -nodynlink))
 (libraries simd_test_builtins stdlib_stable stdlib_upstream_compatible)
 (foreign_archives stubs512))

(rule
 (alias runtest)
 (enabled_if
   (and
    (= %{context_name} "main")
    (= %{architecture} "amd64")
    (<> %{system} macosx)))
 (deps avx512_available.exe basic512_nodynlink.exe)
 (action
  (with-outputs-to
   basic512_nodynlink.out
   (run bash -c "if ./avx512_available.exe; then ./basic512_nodynlink.exe; fi"))))

(rule
 (alias runtest)
 (enabled_if
   (and
    (= %{context_name} "main")
    (= %{architecture} "amd64")
    (<> %{system} macosx)))
 (action
  (diff empty.expected basic512_nodynlink.out)))

(rule
 (alias runtest)
 (enabled_if
   (and
    (= %{context_name} "main")
    (or
     (and
      (= %{architecture} "amd64")
      (<> %{system} macosx))
     (= %{architecture} "arm64"))))
 (action
  (copy basic512_u.ml basic512_u_nodynlink.ml)))

(executable
 (name basic512_u_nodynlink)
 (modules basic512_u_nodynlink)
 (enabled_if
   (and
    (= %{context_name} "main")
    (or
     (and
      (= %{architecture} "amd64")
      (<> %{system} macosx))
     (= %{architecture} "arm64"))))
 (ocamlopt_flags
  (:standard -extension simd_beta (:include ocamlopt_flags512.sexp) -nodynlink))
 (libraries simd_test_builtins stdlib_stable stdlib_upstream_compatible)
 (foreign_archives stubs512))

(rule
 (alias runtest)
 (enabled_if
   (and
    (= %{context_name} "main")
    (= %{architecture} "amd64")
    (<> %{system} macosx)))
 (deps avx512_available.exe basic512_u_nodynlink.exe)
 (action
  (with-outputs-to
   basic512_u_nodynlink.out
   (run bash -c "if ./avx512_available.exe; then ./basic512_u_nodynlink.exe; fi"))))

(rule
 (alias runtest)
 (enabled_if
   (and
    (= %{context_name} "main")
    (= %{architecture} "arm64")))
 (action
  (with-outputs-to
   basic512_u_nodynlink.out
   (run ./basic512_u_nodynlink.exe))))

(rule
 (alias runtest)
 (enabled_if
   (and
    (= %{context_name} "main")
    (or
     (and
      (= %{architecture} "amd64")
      (<> %{system} macosx))
     (= %{architecture} "arm64"))))
 (action
  (diff empty.expected basic512_u_nodynlink.out)))

(rule
 (alias runtest)
 (enabled_if
   (and
    (= %{context_name} "main")
    (= %{architecture} "amd64")
    (<> %{system} macosx)))
 (action
  (copy callback512.ml callback512_nodynlink.ml)))

(executable
 (name callback512_nodynlink)
 (modules callback512_nodynlink)
 (enabled_if
   (and
    (= %{context_name} "main")
    (= %{architecture} "amd64")
    (<> %{system} macosx)))
 (ocamlopt_flags
  (:standard -extension simd_beta (:include ocamlopt_flags512.sexp) -nodynlink))
 (libraries simd_test_builtins stdlib_stable stdlib_upstream_compatible)
 (foreign_archives stubs512))

(rule
 (alias runtest)
 (enabled_if
   (and
    (= %{context_name} "main")
    (= %{architecture} "amd64")
    (<> %{system} macosx)))
 (deps avx512_available.exe callback512_nodynlink.exe)
 (action
  (with-outputs-to
   callback512_nodynlink.out
   (run bash -c "if ./avx512_available.exe; then ./callback512_nodynlink.exe; fi"))))

(rule
 (alias runtest)
 (enabled_if
   (and
    (= %{context_name} "main")
    (= %{architecture} "amd64")
    (<> %{system} macosx)))
 (action
  (diff empty.expected callback512_nodynlink.out)))

(rule
 (alias runtest)
 (enabled_if
   (and
    (= %{context_name} "main")
    (= %{architecture} "amd64")
    (<> %{system} macosx)))
 (action
  (copy consts512.ml consts512_nodynlink.ml)))

(executable
 (name consts512_nodynlink)
 (modules consts512_nodynlink)
 (enabled_if
   (and
    (= %{context_name} "main")
    (= %{architecture} "amd64")
    (<> %{system} macosx)))
 (ocamlopt_flags
  (:standard -extension simd_beta (:include ocamlopt_flags512.sexp) -nodynlink))
 (libraries simd_test_builtins stdlib_stable stdlib_upstream_compatible)
 (foreign_archives stubs512))

(rule
 (alias runtest)
 (enabled_if
   (and
    (= %{context_name} "main")
    (= %{architecture} "amd64")
    (<> %{system} macosx)))
 (deps avx512_available.exe consts512_nodynlink.exe)
 (action
  (with-outputs-to
   consts512_nodynlink.out
   (run bash -c "if ./avx512_available.exe; then ./consts512_nodynlink.exe; fi"))))

(rule
 (alias runtest)
 (enabled_if
   (and
    (= %{context_name} "main")
    (= %{architecture} "amd64")
    (<> %{system} macosx)))
 (action
  (diff empty.expected consts512_nodynlink.out)))

(rule
 (alias runtest)
 (enabled_if
   (and
    (= %{context_name} "main")
    (or
     (and
      (= %{architecture} "amd64")
      (<> %{system} macosx))
     (= %{architecture} "arm64"))))
 (action
  (copy arrays512.ml arrays512_nodynlink.ml)))

(executable
 (name arrays512_nodynlink)
 (modules arrays512_nodynlink)
 (enabled_if
   (and
    (= %{context_name} "main")
    (or
     (and
      (= %{architecture} "amd64")
      (<> %{system} macosx))
     (= %{architecture} "arm64"))))
 (ocamlopt_flags
  (:standard -extension simd_beta (:include ocamlopt_flags512.sexp) -nodynlink))
 (libraries simd_test_builtins stdlib_stable stdlib_upstream_compatible)
 (foreign_archives stubs512))

(rule
 (alias runtest)
 (enabled_if
   (and
    (= %{context_name} "main")
    (= %{architecture} "amd64")
    (<> %{system} macosx)))
 (deps avx512_available.exe arrays512_nodynlink.exe)
 (action
  (with-outputs-to
   arrays512_nodynlink.out
   (run bash -c "if ./avx512_available.exe; then ./arrays512_nodynlink.exe; fi"))))

(rule
 (alias runtest)
 (enabled_if
   (and
    (= %{context_name} "main")
    (= %{architecture} "arm64")))
 (action
  (with-outputs-to
   arrays512_nodynlink.out
   (run ./arrays512_nodynlink.exe))))

(rule
 (alias runtest)
 (enabled_if
   (and
    (= %{context_name} "main")
    (or
     (and
      (= %{architecture} "amd64")
      (<> %{system} macosx))
     (= %{architecture} "arm64"))))
 (action
  (diff empty.expected arrays512_nodynlink.out)))

(rule
 (alias runtest)
 (enabled_if
   (and
    (= %{context_name} "main")
    (or
     (and
      (= %{architecture} "amd64")
      (<> %{system} macosx))
     (= %{architecture} "arm64"))))
 (action
  (copy arrays512_u.ml arrays512_u_nodynlink.ml)))

(executable
 (name arrays512_u_nodynlink)
 (modules arrays512_u_nodynlink)
 (enabled_if
   (and
    (= %{context_name} "main")
    (or
     (and
      (= %{architecture} "amd64")
      (<> %{system} macosx))
     (= %{architecture} "arm64"))))
 (ocamlopt_flags
  (:standard -extension simd_beta (:include ocamlopt_flags512.sexp) -nodynlink))
 (libraries simd_test_builtins stdlib_stable stdlib_upstream_compatible)
 (foreign_archives stubs512))

(rule
 (alias runtest)
 (enabled_if
   (and
    (= %{context_name} "main")
    (= %{architecture} "amd64")
    (<> %{system} macosx)))
 (deps avx512_available.exe arrays512_u_nodynlink.exe)
 (action
  (with-outputs-to
   arrays512_u_nodynlink.out
   (run bash -c "if ./avx512_available.exe; then ./arrays512_u_nodynlink.exe; fi"))))

(rule
 (alias runtest)
 (enabled_if
   (and
    (= %{context_name} "main")
    (= %{architecture} "arm64")))
 (action
  (with-outputs-to
   arrays512_u_nodynlink.out
   (run ./arrays512_u_nodynlink.exe))))

(rule
 (alias runtest)
 (enabled_if
   (and
    (= %{context_name} "main")
    (or
     (and
      (= %{architecture} "amd64")
      (<> %{system} macosx))
     (= %{architecture} "arm64"))))
 (action
  (diff empty.expected arrays512_u_nodynlink.out)))

(rule
 (alias runtest)
 (enabled_if
   (and
    (= %{context_name} "main")
    (= %{architecture} "amd64")
    (<> %{system} macosx)))
 (action
  (copy arrays512_mask.ml arrays512_mask_nodynlink.ml)))

(executable
 (name arrays512_mask_nodynlink)
 (modules arrays512_mask_nodynlink)
 (enabled_if
   (and
    (= %{context_name} "main")
    (= %{architecture} "amd64")
    (<> %{system} macosx)))
 (ocamlopt_flags
  (:standard -extension simd_beta (:include ocamlopt_flags512.sexp) -nodynlink))
 (libraries simd_test_builtins stdlib_stable stdlib_upstream_compatible)
 (foreign_archives stubs512))

(rule
 (alias runtest)
 (enabled_if
   (and
    (= %{context_name} "main")
    (= %{architecture} "amd64")
    (<> %{system} macosx)))
 (deps avx512_available.exe arrays512_mask_nodynlink.exe)
 (action
  (with-outputs-to
   arrays512_mask_nodynlink.out
   (run bash -c "if ./avx512_available.exe; then ./arrays512_mask_nodynlink.exe; fi"))))

(rule
 (alias runtest)
 (enabled_if
   (and
    (= %{context_name} "main")
    (= %{architecture} "amd64")
    (<> %{system} macosx)))
 (action
  (diff empty.expected arrays512_mask_nodynlink.out)))

(rule
 (alias runtest)
 (enabled_if
   (and
    (= %{context_name} "main")
    (= %{architecture} "amd64")
    (<> %{system} macosx)))
 (action
  (copy strings512_mask.ml strings512_mask_nodynlink.ml)))

(executable
 (name strings512_mask_nodynlink)
 (modules strings512_mask_nodynlink)
 (enabled_if
   (and
    (= %{context_name} "main")
    (= %{architecture} "amd64")
    (<> %{system} macosx)))
 (ocamlopt_flags
  (:standard -extension simd_beta (:include ocamlopt_flags512.sexp) -nodynlink))
 (libraries simd_test_builtins stdlib_stable stdlib_upstream_compatible)
 (foreign_archives stubs512))

(rule
 (alias runtest)
 (enabled_if
   (and
    (= %{context_name} "main")
    (= %{architecture} "amd64")
    (<> %{system} macosx)))
 (deps avx512_available.exe strings512_mask_nodynlink.exe)
 (action
  (with-outputs-to
   strings512_mask_nodynlink.out
   (run bash -c "if ./avx512_available.exe; then ./strings512_mask_nodynlink.exe; fi"))))

(rule
 (alias runtest)
 (enabled_if
   (and
    (= %{context_name} "main")
    (= %{architecture} "amd64")
    (<> %{system} macosx)))
 (action
  (diff empty.expected strings512_mask_nodynlink.out)))

(rule
 (alias runtest)
 (enabled_if
   (and
    (= %{context_name} "main")
    (= %{architecture} "amd64")
    (<> %{system} macosx)))
 (action
  (copy extcall512_mask.ml extcall512_mask_nodynlink.ml)))

(executable
 (name extcall512_mask_nodynlink)
 (modules extcall512_mask_nodynlink)
 (enabled_if
   (and
    (= %{context_name} "main")
    (= %{architecture} "amd64")
    (<> %{system} macosx)))
 (ocamlopt_flags
  (:standard -extension simd_beta (:include ocamlopt_flags512.sexp) -nodynlink))
 (libraries simd_test_builtins stdlib_stable stdlib_upstream_compatible)
 (foreign_archives stubs512))

(rule
 (alias runtest)
 (enabled_if
   (and
    (= %{context_name} "main")
    (= %{architecture} "amd64")
    (<> %{system} macosx)))
 (deps avx512_available.exe extcall512_mask_nodynlink.exe)
 (action
  (with-outputs-to
   extcall512_mask_nodynlink.out
   (run bash -c "if ./avx512_available.exe; then ./extcall512_mask_nodynlink.exe; fi"))))

(rule
 (alias runtest)
 (enabled_if
   (and
    (= %{context_name} "main")
    (= %{architecture} "amd64")
    (<> %{system} macosx)))
 (action
  (diff empty.expected extcall512_mask_nodynlink.out)))

(rule
 (alias runtest)
 (enabled_if
   (and
    (= %{context_name} "main")
    (= %{architecture} "amd64")
    (<> %{system} macosx)))
 (action
  (copy basic512.ml basic512_internal_assembler.ml)))

(executable
 (name basic512_internal_assembler)
 (modules basic512_internal_assembler)
 (enabled_if
   (and
    (= %{context_name} "main")
    (= %{architecture} "amd64")
    (<> %{system} macosx)))
 (ocamlopt_flags
  (:standard -extension simd_beta (:include ocamlopt_flags512.sexp) -internal-assembler))
 (libraries simd_test_builtins stdlib_stable stdlib_upstream_compatible)
 (foreign_archives stubs512))

(rule
 (alias runtest)
 (enabled_if
   (and
    (= %{context_name} "main")
    (= %{architecture} "amd64")
    (<> %{system} macosx)))
 (deps avx512_available.exe basic512_internal_assembler.exe)
 (action
  (with-outputs-to
   basic512_internal_assembler.out
   (run bash -c "if ./avx512_available.exe; then ./basic512_internal_assembler.exe; fi"))))

(rule
 (alias runtest)
 (enabled_if
   (and
    (= %{context_name} "main")
    (= %{architecture} "amd64")
    (<> %{system} macosx)))
 (action
  (diff empty.expected basic512_internal_assembler.out)))

(rule
 (alias runtest)
 (enabled_if
   (and
    (= %{context_name} "main")
    (= %{architecture} "amd64")
    (<> %{system} macosx)))
 (action
  (copy basic512_u.ml basic512_u_internal_assembler.ml)))

(executable
 (name basic512_u_internal_assembler)
 (modules basic512_u_internal_assembler)
 (enabled_if
   (and
    (= %{context_name} "main")
    (= %{architecture} "amd64")
    (<> %{system} macosx)))
 (ocamlopt_flags
  (:standard -extension simd_beta (:include ocamlopt_flags512.sexp) -internal-assembler))
 (libraries simd_test_builtins stdlib_stable stdlib_upstream_compatible)
 (foreign_archives stubs512))

(rule
 (alias runtest)
 (enabled_if
   (and
    (= %{context_name} "main")
    (= %{architecture} "amd64")
    (<> %{system} macosx)))
 (deps avx512_available.exe basic512_u_internal_assembler.exe)
 (action
  (with-outputs-to
   basic512_u_internal_assembler.out
   (run bash -c "if ./avx512_available.exe; then ./basic512_u_internal_assembler.exe; fi"))))

(rule
 (alias runtest)
 (enabled_if
   (and
    (= %{context_name} "main")
    (= %{architecture} "amd64")
    (<> %{system} macosx)))
 (action
  (diff empty.expected basic512_u_internal_assembler.out)))

(rule
 (alias runtest)
 (enabled_if
   (and
    (= %{context_name} "main")
    (= %{architecture} "amd64")
    (<> %{system} macosx)))
 (action
  (copy callback512.ml callback512_internal_assembler.ml)))

(executable
 (name callback512_internal_assembler)
 (modules callback512_internal_assembler)
 (enabled_if
   (and
    (= %{context_name} "main")
    (= %{architecture} "amd64")
    (<> %{system} macosx)))
 (ocamlopt_flags
  (:standard -extension simd_beta (:include ocamlopt_flags512.sexp) -internal-assembler))
 (libraries simd_test_builtins stdlib_stable stdlib_upstream_compatible)
 (foreign_archives stubs512))

(rule
 (alias runtest)
 (enabled_if
   (and
    (= %{context_name} "main")
    (= %{architecture} "amd64")
    (<> %{system} macosx)))
 (deps avx512_available.exe callback512_internal_assembler.exe)
 (action
  (with-outputs-to
   callback512_internal_assembler.out
   (run bash -c "if ./avx512_available.exe; then ./callback512_internal_assembler.exe; fi"))))

(rule
 (alias runtest)
 (enabled_if
   (and
    (= %{context_name} "main")
    (= %{architecture} "amd64")
    (<> %{system} macosx)))
 (action
  (diff empty.expected callback512_internal_assembler.out)))

(rule
 (alias runtest)
 (enabled_if
   (and
    (= %{context_name} "main")
    (= %{architecture} "amd64")
    (<> %{system} macosx)))
 (action
  (copy consts512.ml consts512_internal_assembler.ml)))

(executable
 (name consts512_internal_assembler)
 (modules consts512_internal_assembler)
 (enabled_if
   (and
    (= %{context_name} "main")
    (= %{architecture} "amd64")
    (<> %{system} macosx)))
 (ocamlopt_flags
  (:standard -extension simd_beta (:include ocamlopt_flags512.sexp) -internal-assembler))
 (libraries simd_test_builtins stdlib_stable stdlib_upstream_compatible)
 (foreign_archives stubs512))

(rule
 (alias runtest)
 (enabled_if
   (and
    (= %{context_name} "main")
    (= %{architecture} "amd64")
    (<> %{system} macosx)))
 (deps avx512_available.exe consts512_internal_assembler.exe)
 (action
  (with-outputs-to
   consts512_internal_assembler.out
   (run bash -c "if ./avx512_available.exe; then ./consts512_internal_assembler.exe; fi"))))

(rule
 (alias runtest)
 (enabled_if
   (and
    (= %{context_name} "main")
    (= %{architecture} "amd64")
    (<> %{system} macosx)))
 (action
  (diff empty.expected consts512_internal_assembler.out)))

(rule
 (alias runtest)
 (enabled_if
   (and
    (= %{context_name} "main")
    (= %{architecture} "amd64")
    (<> %{system} macosx)))
 (action
  (copy arrays512.ml arrays512_internal_assembler.ml)))

(executable
 (name arrays512_internal_assembler)
 (modules arrays512_internal_assembler)
 (enabled_if
   (and
    (= %{context_name} "main")
    (= %{architecture} "amd64")
    (<> %{system} macosx)))
 (ocamlopt_flags
  (:standard -extension simd_beta (:include ocamlopt_flags512.sexp) -internal-assembler))
 (libraries simd_test_builtins stdlib_stable stdlib_upstream_compatible)
 (foreign_archives stubs512))

(rule
 (alias runtest)
 (enabled_if
   (and
    (= %{context_name} "main")
    (= %{architecture} "amd64")
    (<> %{system} macosx)))
 (deps avx512_available.exe arrays512_internal_assembler.exe)
 (action
  (with-outputs-to
   arrays512_internal_assembler.out
   (run bash -c "if ./avx512_available.exe; then ./arrays512_internal_assembler.exe; fi"))))

(rule
 (alias runtest)
 (enabled_if
   (and
    (= %{context_name} "main")
    (= %{architecture} "amd64")
    (<> %{system} macosx)))
 (action
  (diff empty.expected arrays512_internal_assembler.out)))

(rule
 (alias runtest)
 (enabled_if
   (and
    (= %{context_name} "main")
    (= %{architecture} "amd64")
    (<> %{system} macosx)))
 (action
  (copy arrays512_u.ml arrays512_u_internal_assembler.ml)))

(executable
 (name arrays512_u_internal_assembler)
 (modules arrays512_u_internal_assembler)
 (enabled_if
   (and
    (= %{context_name} "main")
    (= %{architecture} "amd64")
    (<> %{system} macosx)))
 (ocamlopt_flags
  (:standard -extension simd_beta (:include ocamlopt_flags512.sexp) -internal-assembler))
 (libraries simd_test_builtins stdlib_stable stdlib_upstream_compatible)
 (foreign_archives stubs512))

(rule
 (alias runtest)
 (enabled_if
   (and
    (= %{context_name} "main")
    (= %{architecture} "amd64")
    (<> %{system} macosx)))
 (deps avx512_available.exe arrays512_u_internal_assembler.exe)
 (action
  (with-outputs-to
   arrays512_u_internal_assembler.out
   (run bash -c "if ./avx512_available.exe; then ./arrays512_u_internal_assembler.exe; fi"))))

(rule
 (alias runtest)
 (enabled_if
   (and
    (= %{context_name} "main")
    (= %{architecture} "amd64")
    (<> %{system} macosx)))
 (action
  (diff empty.expected arrays512_u_internal_assembler.out)))

(rule
 (alias runtest)
 (enabled_if
   (and
    (= %{context_name} "main")
    (= %{architecture} "amd64")
    (<> %{system} macosx)))
 (action
  (copy arrays512_mask.ml arrays512_mask_internal_assembler.ml)))

(executable
 (name arrays512_mask_internal_assembler)
 (modules arrays512_mask_internal_assembler)
 (enabled_if
   (and
    (= %{context_name} "main")
    (= %{architecture} "amd64")
    (<> %{system} macosx)))
 (ocamlopt_flags
  (:standard -extension simd_beta (:include ocamlopt_flags512.sexp) -internal-assembler))
 (libraries simd_test_builtins stdlib_stable stdlib_upstream_compatible)
 (foreign_archives stubs512))

(rule
 (alias runtest)
 (enabled_if
   (and
    (= %{context_name} "main")
    (= %{architecture} "amd64")
    (<> %{system} macosx)))
 (deps avx512_available.exe arrays512_mask_internal_assembler.exe)
 (action
  (with-outputs-to
   arrays512_mask_internal_assembler.out
   (run bash -c "if ./avx512_available.exe; then ./arrays512_mask_internal_assembler.exe; fi"))))

(rule
 (alias runtest)
 (enabled_if
   (and
    (= %{context_name} "main")
    (= %{architecture} "amd64")
    (<> %{system} macosx)))
 (action
  (diff empty.expected arrays512_mask_internal_assembler.out)))

(rule
 (alias runtest)
 (enabled_if
   (and
    (= %{context_name} "main")
    (= %{architecture} "amd64")
    (<> %{system} macosx)))
 (action
  (copy strings512_mask.ml strings512_mask_internal_assembler.ml)))

(executable
 (name strings512_mask_internal_assembler)
 (modules strings512_mask_internal_assembler)
 (enabled_if
   (and
    (= %{context_name} "main")
    (= %{architecture} "amd64")
    (<> %{system} macosx)))
 (ocamlopt_flags
  (:standard -extension simd_beta (:include ocamlopt_flags512.sexp) -internal-assembler))
 (libraries simd_test_builtins stdlib_stable stdlib_upstream_compatible)
 (foreign_archives stubs512))

(rule
 (alias runtest)
 (enabled_if
   (and
    (= %{context_name} "main")
    (= %{architecture} "amd64")
    (<> %{system} macosx)))
 (deps avx512_available.exe strings512_mask_internal_assembler.exe)
 (action
  (with-outputs-to
   strings512_mask_internal_assembler.out
   (run bash -c "if ./avx512_available.exe; then ./strings512_mask_internal_assembler.exe; fi"))))

(rule
 (alias runtest)
 (enabled_if
   (and
    (= %{context_name} "main")
    (= %{architecture} "amd64")
    (<> %{system} macosx)))
 (action
  (diff empty.expected strings512_mask_internal_assembler.out)))

(rule
 (alias runtest)
 (enabled_if
   (and
    (= %{context_name} "main")
    (= %{architecture} "amd64")
    (<> %{system} macosx)))
 (action
  (copy extcall512_mask.ml extcall512_mask_internal_assembler.ml)))

(executable
 (name extcall512_mask_internal_assembler)
 (modules extcall512_mask_internal_assembler)
 (enabled_if
   (and
    (= %{context_name} "main")
    (= %{architecture} "amd64")
    (<> %{system} macosx)))
 (ocamlopt_flags
  (:standard -extension simd_beta (:include ocamlopt_flags512.sexp) -internal-assembler))
 (libraries simd_test_builtins stdlib_stable stdlib_upstream_compatible)
 (foreign_archives stubs512))

(rule
 (alias runtest)
 (enabled_if
   (and
    (= %{context_name} "main")
    (= %{architecture} "amd64")
    (<> %{system} macosx)))
 (deps avx512_available.exe extcall512_mask_internal_assembler.exe)
 (action
  (with-outputs-to
   extcall512_mask_internal_assembler.out
   (run bash -c "if ./avx512_available.exe; then ./extcall512_mask_internal_assembler.exe; fi"))))

(rule
 (alias runtest)
 (enabled_if
   (and
    (= %{context_name} "main")
    (= %{architecture} "amd64")
    (<> %{system} macosx)))
 (action
  (diff empty.expected extcall512_mask_internal_assembler.out)))

(rule
 (alias runtest)
 (enabled_if
   (and
    (= %{context_name} "main")
    (= %{architecture} "amd64")
    (<> %{system} macosx)))
 (action
  (copy extcall512_mask.ml extcall512_mask_flambda2_reaper__reaper_local_fields.ml)))

(executable
 (name extcall512_mask_flambda2_reaper__reaper_local_fields)
 (modules extcall512_mask_flambda2_reaper__reaper_local_fields)
 (enabled_if
   (and
    (= %{context_name} "main")
    (= %{architecture} "amd64")
    (<> %{system} macosx)))
 (ocamlopt_flags
  (:standard -extension simd_beta (:include ocamlopt_flags512.sexp) -flambda2-reaper -reaper-local-fields))
 (libraries simd_test_builtins stdlib_stable stdlib_upstream_compatible)
 (foreign_archives stubs512))

(rule
 (alias runtest)
 (enabled_if
   (and
    (= %{context_name} "main")
    (= %{architecture} "amd64")
    (<> %{system} macosx)))
 (deps avx512_available.exe extcall512_mask_flambda2_reaper__reaper_local_fields.exe)
 (action
  (with-outputs-to
   extcall512_mask_flambda2_reaper__reaper_local_fields.out
   (run bash -c "if ./avx512_available.exe; then ./extcall512_mask_flambda2_reaper__reaper_local_fields.exe; fi"))))

(rule
 (alias runtest)
 (enabled_if
   (and
    (= %{context_name} "main")
    (= %{architecture} "amd64")
    (<> %{system} macosx)))
 (action
  (diff empty.expected extcall512_mask_flambda2_reaper__reaper_local_fields.out)))

(executable
 (name box512)
 (modules box512)
 (enabled_if
   (and
    (= %{context_name} "main")
    (= %{architecture} "amd64")
    (<> %{system} macosx)))
 (ocamlopt_flags
  (:standard -extension simd_beta (:include ocamlopt_flags512.sexp) -extension layouts_alpha))
 (libraries simd_test_builtins stdlib_stable stdlib_upstream_compatible)
 (foreign_archives stubs512))

(rule
 (alias runtest)
 (enabled_if
   (and
    (= %{context_name} "main")
    (= %{architecture} "amd64")
    (<> %{system} macosx)))
 (deps avx512_available.exe box512.exe)
 (action
  (with-outputs-to
   box512.out
   (run bash -c "if ./avx512_available.exe; then ./box512.exe; fi"))))

(rule
 (alias runtest)
 (enabled_if
   (and
    (= %{context_name} "main")
    (= %{architecture} "amd64")
    (<> %{system} macosx)))
 (action
  (diff empty.expected box512.out)))

(rule
 (alias runtest)
 (enabled_if
   (and
    (= %{context_name} "main")
    (= %{architecture} "amd64")
    (<> %{system} macosx)))
 (action
  (copy box512.ml box512_O3.ml)))

(executable
 (name box512_O3)
 (modules box512_O3)
 (enabled_if
   (and
    (= %{context_name} "main")
    (= %{architecture} "amd64")
    (<> %{system} macosx)))
 (ocamlopt_flags
  (:standard -extension simd_beta (:include ocamlopt_flags512.sexp) -extension layouts_alpha -O3))
 (libraries simd_test_builtins stdlib_stable stdlib_upstream_compatible)
 (foreign_archives stubs512))

(rule
 (alias runtest)
 (enabled_if
   (and
    (= %{context_name} "main")
    (= %{architecture} "amd64")
    (<> %{system} macosx)))
 (deps avx512_available.exe box512_O3.exe)
 (action
  (with-outputs-to
   box512_O3.out
   (run bash -c "if ./avx512_available.exe; then ./box512_O3.exe; fi"))))

(rule
 (alias runtest)
 (enabled_if
   (and
    (= %{context_name} "main")
    (= %{architecture} "amd64")
    (<> %{system} macosx)))
 (action
  (diff empty.expected box512_O3.out)))

(rule
 (alias runtest)
 (enabled_if
   (and
    (= %{context_name} "main")
    (= %{architecture} "amd64")
    (<> %{system} macosx)))
 (action
  (copy box512.ml box512_Oclassic.ml)))

(executable
 (name box512_Oclassic)
 (modules box512_Oclassic)
 (enabled_if
   (and
    (= %{context_name} "main")
    (= %{architecture} "amd64")
    (<> %{system} macosx)))
 (ocamlopt_flags
  (:standard -extension simd_beta (:include ocamlopt_flags512.sexp) -extension layouts_alpha -Oclassic))
 (libraries simd_test_builtins stdlib_stable stdlib_upstream_compatible)
 (foreign_archives stubs512))

(rule
 (alias runtest)
 (enabled_if
   (and
    (= %{context_name} "main")
    (= %{architecture} "amd64")
    (<> %{system} macosx)))
 (deps avx512_available.exe box512_Oclassic.exe)
 (action
  (with-outputs-to
   box512_Oclassic.out
   (run bash -c "if ./avx512_available.exe; then ./box512_Oclassic.exe; fi"))))

(rule
 (alias runtest)
 (enabled_if
   (and
    (= %{context_name} "main")
    (= %{architecture} "amd64")
    (<> %{system} macosx)))
 (action
  (diff empty.expected box512_Oclassic.out)))

(rule
 (alias runtest)
 (enabled_if
   (and
    (= %{context_name} "main")
    (= %{architecture} "amd64")
    (<> %{system} macosx)))
 (action
  (copy box512.ml box512_flambda2_reaper.ml)))

(executable
 (name box512_flambda2_reaper)
 (modules box512_flambda2_reaper)
 (enabled_if
   (and
    (= %{context_name} "main")
    (= %{architecture} "amd64")
    (<> %{system} macosx)))
 (ocamlopt_flags
  (:standard -extension simd_beta (:include ocamlopt_flags512.sexp) -extension layouts_alpha -flambda2-reaper))
 (libraries simd_test_builtins stdlib_stable stdlib_upstream_compatible)
 (foreign_archives stubs512))

(rule
 (alias runtest)
 (enabled_if
   (and
    (= %{context_name} "main")
    (= %{architecture} "amd64")
    (<> %{system} macosx)))
 (deps avx512_available.exe box512_flambda2_reaper.exe)
 (action
  (with-outputs-to
   box512_flambda2_reaper.out
   (run bash -c "if ./avx512_available.exe; then ./box512_flambda2_reaper.exe; fi"))))

(rule
 (alias runtest)
 (enabled_if
   (and
    (= %{context_name} "main")
    (= %{architecture} "amd64")
    (<> %{system} macosx)))
 (action
  (diff empty.expected box512_flambda2_reaper.out)))

(rule
 (alias runtest)
 (enabled_if
   (and
    (= %{context_name} "main")
    (= %{architecture} "amd64")
    (<> %{system} macosx)))
 (action
  (copy box512.ml box512_O3__flambda2_reaper__reaper_local_fields.ml)))

(executable
 (name box512_O3__flambda2_reaper__reaper_local_fields)
 (modules box512_O3__flambda2_reaper__reaper_local_fields)
 (enabled_if
   (and
    (= %{context_name} "main")
    (= %{architecture} "amd64")
    (<> %{system} macosx)))
 (ocamlopt_flags
  (:standard -extension simd_beta (:include ocamlopt_flags512.sexp) -extension layouts_alpha -O3 -flambda2-reaper -reaper-local-fields))
 (libraries simd_test_builtins stdlib_stable stdlib_upstream_compatible)
 (foreign_archives stubs512))

(rule
 (alias runtest)
 (enabled_if
   (and
    (= %{context_name} "main")
    (= %{architecture} "amd64")
    (<> %{system} macosx)))
 (deps avx512_available.exe box512_O3__flambda2_reaper__reaper_local_fields.exe)
 (action
  (with-outputs-to
   box512_O3__flambda2_reaper__reaper_local_fields.out
   (run bash -c "if ./avx512_available.exe; then ./box512_O3__flambda2_reaper__reaper_local_fields.exe; fi"))))

(rule
 (alias runtest)
 (enabled_if
   (and
    (= %{context_name} "main")
    (= %{architecture} "amd64")
    (<> %{system} macosx)))
 (action
  (diff empty.expected box512_O3__flambda2_reaper__reaper_local_fields.out)))

(rule
 (alias runtest)
 (enabled_if
   (and
    (= %{context_name} "main")
    (= %{architecture} "amd64")
    (<> %{system} macosx)))
 (action
  (copy box512.ml box512_O3__flambda2_join_algorithm_n_way.ml)))

(executable
 (name box512_O3__flambda2_join_algorithm_n_way)
 (modules box512_O3__flambda2_join_algorithm_n_way)
 (enabled_if
   (and
    (= %{context_name} "main")
    (= %{architecture} "amd64")
    (<> %{system} macosx)))
 (ocamlopt_flags
  (:standard -extension simd_beta (:include ocamlopt_flags512.sexp) -extension layouts_alpha -O3 -flambda2-join-algorithm n-way))
 (libraries simd_test_builtins stdlib_stable stdlib_upstream_compatible)
 (foreign_archives stubs512))

(rule
 (alias runtest)
 (enabled_if
   (and
    (= %{context_name} "main")
    (= %{architecture} "amd64")
    (<> %{system} macosx)))
 (deps avx512_available.exe box512_O3__flambda2_join_algorithm_n_way.exe)
 (action
  (with-outputs-to
   box512_O3__flambda2_join_algorithm_n_way.out
   (run bash -c "if ./avx512_available.exe; then ./box512_O3__flambda2_join_algorithm_n_way.exe; fi"))))

(rule
 (alias runtest)
 (enabled_if
   (and
    (= %{context_name} "main")
    (= %{architecture} "amd64")
    (<> %{system} macosx)))
 (action
  (diff empty.expected box512_O3__flambda2_join_algorithm_n_way.out)))
