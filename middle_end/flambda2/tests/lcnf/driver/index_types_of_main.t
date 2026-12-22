The check of index types accepts what the export accepts. Lean moves the
index out of main into a closed term, which the export leaves in main and
does not lower. The exporter, which the check runs directly, looks for lean
on the path.

  $ case ${LEAN:-lean} in */*) PATH=$(dirname "$LEAN"):$PATH ;; esac
  $ cat > Indexofmain.lean <<'END'
  > inductive Mixed where | none | one (n : Nat) | some
  > @[noinline] def ofNat (n : Nat) : Mixed := if n == 0 then .none else .one n
  > def main : IO Unit := IO.println (ofNat 7).ctorIdx
  > END
  $ ocamlopt_lean -O3 -I _lean -c Indexofmain.lean
  $ ocamlopt_lean -O3 -I _lean Indexofmain.cmx -o indexofmain.exe
  $ ./indexofmain.exe
  1
  $ LEAN_PATH=_lean "${LEAN:-lean}" --run \
  >   ../../../../../lean/tools/LcnfExport.lean --check-index-types \
  >   Indexofmain > lcnfexport.log 2>&1
  $ grep -o -F 'declarations rejected: 0' lcnfexport.log
  declarations rejected: 0
