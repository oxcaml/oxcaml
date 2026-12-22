-lean-version prints the content of lean/VERSION, which names the Lean
toolchain that the compiler needs, and nothing else. It needs no Lean, no
input file and no other option. The boot compiler prints the same, if it
has been built in this tree.

ocamlopt.opt is the compiler that ocamlopt_lean runs. The boot compiler is
the ocamlopt of the directory _bootinstall/bin of the search path, with
which Dune builds the compiler.

  $ installed=$(command -v ocamlopt.opt)
  $ boot=
  $ saved_ifs=$IFS
  $ IFS=:
  $ for dir in $PATH; do
  >   case $dir in
  >     */_bootinstall/bin) boot=$dir/ocamlopt ;;
  >   esac
  > done
  $ IFS=$saved_ifs

The search path is the empty directory, so that no Lean is found.

  $ for compiler in "$installed" "$boot"; do
  >   if [ ! -x "$compiler" ]; then continue; fi
  >   rm -rf leanversion
  >   mkdir leanversion
  >   (cd leanversion && PATH=$PWD "$compiler" -lean-version) \
  >     > leanversion.out 2> leanversion.err || echo "-lean-version fails"
  >   cmp leanversion.out ../../../../../lean/VERSION
  >   cat leanversion.err
  >   ls -A leanversion
  > done
