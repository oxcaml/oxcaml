With -lean-stub-missing-externs, code that cannot be compiled is reported
by warning 223 [lean-unsupported]. The warning is printed by default, and
-w and -warn-error control it as they control any other warning. A
primitive that the runtime lacks is also reported where it is used as a
closure. Lean does not generate such a use, since the closure of a
primitive is that of its boxed version, so the file is written by hand.

  $ unsupported="Lean module Stubwarning: unsupported; the program fails \
  > if it reaches this code:"
  $ message="$unsupported absent, for which Lean provided no code"
  $ : > Stubwarning.mli
  $ ocamlopt_lean -O3 -I _lean -c Stubwarning.mli
  $ cat > Stubwarning.lcnf <<END
  > (lcnf 9 "Stubwarning")
  > (decl "f" dep ((0 "a" "tobj")) "tobj" (noloc) default
  >  (code (let 1 "r" "tobj" (fap "absent" 0) (ret 1))))
  > (missing "absent")
  > (decl "g" dep ((0 "a" "tobj")) "obj" (noloc) default
  >  (code (let 1 "r" "obj" (pap "noSuchFunction") (ret 1))))
  > (decl "noSuchFunction" dep ((0 "a" "tobj")) "tobj" (noloc) default
  >  (extern "lean_no_such_function"))
  > END
  $ ocamlopt_lean -O3 -I _lean -lean-stub-missing-externs -c Stubwarning.lcnf \
  >   > warning.log 2>&1
  $ grep -o -F -e "Warning 223 [lean-unsupported]: $message" warning.log
  Warning 223 [lean-unsupported]: Lean module Stubwarning: unsupported; the program fails if it reaches this code: absent, for which Lean provided no code
  $ grep -o -F -e "Warning 223 [lean-unsupported]: $unsupported in g: \
  > noSuchFunction is the primitive lean_no_such_function, which the OxCaml \
  > Lean runtime does not implement" warning.log
  Warning 223 [lean-unsupported]: Lean module Stubwarning: unsupported; the program fails if it reaches this code: in g: noSuchFunction is the primitive lean_no_such_function, which the OxCaml Lean runtime does not implement
  $ ocamlopt_lean -O3 -I _lean -lean-stub-missing-externs -w -223 \
  >   -c Stubwarning.lcnf
  $ ocamlopt_lean -O3 -I _lean -lean-stub-missing-externs \
  >   -w -lean-unsupported -c Stubwarning.lcnf
  $ ocamlopt_lean -O3 -I _lean -lean-stub-missing-externs -warn-error +223 \
  >   -c Stubwarning.lcnf > error.log 2>&1
  [2]
  $ grep -o -F -e "Error (warning 223 [lean-unsupported]): $message" error.log
  Error (warning 223 [lean-unsupported]): Lean module Stubwarning: unsupported; the program fails if it reaches this code: absent, for which Lean provided no code
