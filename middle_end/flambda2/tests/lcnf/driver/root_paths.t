The module of a file is given by its path below -lean-root, whether the
file and the root are given as relative or absolute paths. A file that is
not below the root is rejected.

  $ mkdir -p rooted/Deep
  $ echo 'def deep : Nat := 7' > rooted/Deep/Absolute.lean
  $ ocamlopt_lean -O3 -I _lean -lean-root rooted \
  >   -c "$PWD/rooted/Deep/Absolute.lean"
  $ ocamlopt_lean -O3 -I _lean -lean-root "$PWD/rooted" \
  >   -c rooted/Deep/Absolute.lean
  $ ls rooted/Deep__Absolute.cmx
  rooted/Deep__Absolute.cmx
  $ mkdir repairs
  $ cat > repairs/Repair.lean <<END
  > prelude
  > import Init.Data.Repr
  > def repaired (n : Nat) : String := (repr n).pretty
  > END
  $ ocamlopt_lean -O3 -I _lean -lean-root rooted/Deep -c repairs/Repair.lean \
  >   > outside.log 2>&1
  [2]
  $ grep -o 'is not below the Lean root directory rooted/Deep' outside.log
  is not below the Lean root directory rooted/Deep
