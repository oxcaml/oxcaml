OCAMLPARAM accepts lean-root, lean-allow-unsafe-casts and lean. A setting
after the _ replaces the option of the command line.

  $ mkdir -p rooted/Deep
  $ echo 'def deep : Nat := 7' > rooted/Deep/Rooted.lean
  $ OCAMLPARAM=lean-root=rooted,_ ocamlopt_lean -O3 -I _lean \
  >   -c rooted/Deep/Rooted.lean
  $ ls rooted/Deep__Rooted.cmx
  rooted/Deep__Rooted.cmx
  $ cat > Castparam.lean <<'END'
  > inductive Shape where | dot | circle (r : Nat)
  > inductive Paint where | red | green
  > unsafe def paint (s : Shape) : Paint := unsafeCast s
  > END
  $ ocamlopt_lean -O3 -I _lean -c Castparam.lean > castparam.log 2>&1
  [2]
  $ grep -o -F -e "-lean-allow-unsafe-casts" castparam.log
  -lean-allow-unsafe-casts
  $ OCAMLPARAM=_,lean-allow-unsafe-casts=1 ocamlopt_lean -O3 -I _lean \
  >   -c Castparam.lean
  $ echo 'def seven : Nat := 7' > Noexecutable.lean
  $ OCAMLPARAM=_,lean=./no_such_lean ocamlopt_lean -O3 -I _lean \
  >   -c Noexecutable.lean > noexecutable.log 2>&1
  [2]
  $ grep -o -m 1 -F './no_such_lean' noexecutable.log | head -n 1
  ./no_such_lean
