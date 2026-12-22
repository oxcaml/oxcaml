Every constructor index of Lean's libraries gets its type from the rerun of
Lean's mono passes. This is the check to look at first when the pinned
Lean changes: a pass that has changed gives declarations that the rerun no
longer reproduces, and the exporter prints each of them with the cause.

The exporter is run on the compiled files of its modules, which a
compilation leaves in the Lean directory. It looks for lean on the path.

  $ case ${LEAN:-lean} in */*) PATH=$(dirname "$LEAN"):$PATH ;; esac
  $ echo 'def indexProbe : Nat := 1' > Indexprobe.lean
  $ ocamlopt_lean -O3 -I _lean -c Indexprobe.lean
  $ LEAN_PATH=_lean "${LEAN:-lean}" --run \
  >   ../../../../../lean/tools/LcnfExport.lean --check-index-types Init Std \
  >   Lean > check.log 2>&1
  $ grep -o 'declarations rejected: 0' check.log
  declarations rejected: 0
