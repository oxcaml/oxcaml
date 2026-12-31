A hand-written interface of a Lean module, either beside the source or
where the interface of its unit is written, is rejected before anything is
written. The interface is generated from the Lean code, and there is not
yet any check of a hand-written interface against the generated one.

  $ compile_iface() {
  >   (cd handiface && ocamlopt_lean -O3 -I ../_lean -lean-dir ../_lean \
  >     -lean-root . -c Handdir/Iface.lean)
  > }
  $ mkdir -p handiface/Handdir
  $ echo 'def word : String := "generated"' > handiface/Handdir/Iface.lean
  $ for mli in Handdir/Iface.mli Handdir__Iface.mli; do
  >   echo 'val word : int' > "handiface/$mli"
  >   cp "handiface/$mli" handiface.mli
  >   (cd handiface && find . | sort) > handiface.before
  >   compile_iface > handiface.log 2>&1
  >   echo "exit $?"
  >   grep -o -F "$mli for this Lean module" handiface.log
  >   (cd handiface && find . | sort) > handiface.after
  >   cmp handiface.before handiface.after
  >   cmp handiface.mli "handiface/$mli"
  >   ls _lean | grep '^Handdir'
  >   rm "handiface/$mli"
  > done
  exit 2
  Handdir/Iface.mli for this Lean module
  exit 2
  Handdir__Iface.mli for this Lean module
  $ compile_iface
  $ grep '^val word : string$' _lean/Handdir__Iface.mli
  val word : string
