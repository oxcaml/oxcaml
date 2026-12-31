A file of LCNF code that does not match what the exporter writes is
rejected, with a message that points at the offending form, regardless of
the options.

  $ malformed() {
  >   {
  >     echo '(lcnf 9 "Badlcnf")'
  >     echo '(decl "test" dep ((0 "n" "tobj")) "tobj" (noloc) default'
  >     printf ' %s)\n' "$2"
  >     echo '(inductive "T" (ctor "T.a" 0 0 0 0 (scalars))'
  >     echo ' (ctor "T.b" 1 1 0 1 (scalars (0 "UInt8"))))'
  >     printf '%s\n' "${3:-}"
  >   } > Badlcnf.lcnf
  >   for option in '' -lean-stub-missing-externs; do
  >     ocamlopt_lean -O3 -I _lean $option -c Badlcnf.lcnf > bad.log 2>&1
  >     echo "exit $?"
  >     grep -o -F -e "$1" bad.log
  >   done
  > }
  $ ret='(code (ret 0))'
  $ : > Badlcnf.mli
  $ ocamlopt_lean -O3 -I _lean -c Badlcnf.mli
  $ malformed "Expected root or dep, got rot" \
  >   "$ret" '(decl "other" rot () "tobj" (noloc) default (code (unreach)))'
  exit 2
  Expected root or dep, got rot
  exit 2
  Expected root or dep, got rot
  $ malformed 'Expected a decimal UInt8 in [0, 255], got 300' \
  >   '(code (let 1 "i" "UInt8" (u8 300) (ret 0)))'
  exit 2
  Expected a decimal UInt8 in [0, 255], got 300
  exit 2
  Expected a decimal UInt8 in [0, 255], got 300
  $ malformed "Expected a decimal variable, got 0x1" \
  >   '(code (ret 0x1))'
  exit 2
  Expected a decimal variable, got 0x1
  exit 2
  Expected a decimal variable, got 0x1
  $ malformed "Expected a quoted decimal number" \
  >   '(code (let 1 "i" "tobj" (nat "-42") (ret 1)))'
  exit 2
  Expected a quoted decimal number
  exit 2
  Expected a quoted decimal number
  $ malformed "Literal of type obj bound to variable 1 of type UInt64" \
  >   '(code (let 1 "i" "UInt64" (nat "1") (ret 0)))'
  exit 2
  Literal of type obj bound to variable 1 of type UInt64
  exit 2
  Literal of type obj bound to variable 1 of type UInt64
  $ malformed "Literal of type UInt32 bound to variable 1 of type UInt8" \
  >   '(code (let 1 "i" "UInt8" (u32 70000) (ret 0)))'
  exit 2
  Literal of type UInt32 bound to variable 1 of type UInt8
  exit 2
  Literal of type UInt32 bound to variable 1 of type UInt8
  $ malformed "Application of closure 0 to no arguments" \
  >   '(code (let 1 "r" "tobj" (ap 0) (ret 1)))'
  exit 2
  Application of closure 0 to no arguments
  exit 2
  Application of closure 0 to no arguments
  $ malformed "Unknown escape in a string" \
  >   '(code (let 1 "s" "tobj" (str "a\q") (ret 1)))'
  exit 2
  Unknown escape in a string
  exit 2
  Unknown escape in a string
  $ malformed "Variable 0 is bound twice in this declaration" \
  >   '(code (let 0 "e" "tobj" (erased) (ret 0)))'
  exit 2
  Variable 0 is bound twice in this declaration
  exit 2
  Variable 0 is bound twice in this declaration
  $ malformed "Type T is given twice" "$ret" \
  >   '(inductive "T" (ctor "T.c" 0 0 0 0 (scalars)))'
  exit 2
  Type T is given twice
  exit 2
  Type T is given twice
  $ malformed "init-order names nonesuch, which is not declared" \
  >   "$ret" '(init-order "nonesuch")'
  exit 2
  init-order names nonesuch, which is not declared
  exit 2
  init-order names nonesuch, which is not declared
  $ malformed "Expected a decimal tag in [0, 243], got 300" \
  >   '(code (let 1 "v" "tobj" (object 300 0) (ret 1)))'
  exit 2
  Expected a decimal tag in [0, 243], got 300
  exit 2
  Expected a decimal tag in [0, 243], got 300
  $ malformed "Constructor T.a has 0 object fields; got 1" \
  >   '(code (let 1 "v" "tobj" (mk "T.a" 0) (ret 1)))'
  exit 2
  Constructor T.a has 0 object fields; got 1
  exit 2
  Constructor T.a has 0 object fields; got 1
  $ malformed "T.b has no scalar of type UInt8 at byte 700" \
  >   '(code (let 1 "v" "obj" (mk "T.b" 0) (sset 1 1 700 0 "UInt8" (ret 1))))'
  exit 2
  T.b has no scalar of type UInt8 at byte 700
  exit 2
  T.b has no scalar of type UInt8 at byte 700
  $ malformed "sset of T.b with base 0; expected 1" \
  >   '(code (let 1 "v" "obj" (mk "T.b" 0) (sset 1 0 0 0 "UInt8" (ret 1))))'
  exit 2
  sset of T.b with base 0; expected 1
  exit 2
  sset of T.b with base 0; expected 1
  $ malformed "sproj of T.b with base 77; expected 1" \
  >   '(code (let 1 "v" "obj" (mk "T.b" 0)
  >       (let 2 "s" "UInt8" (sproj 77 0 1) (ret 0))))'
  exit 2
  sproj of T.b with base 77; expected 1
  exit 2
  sproj of T.b with base 77; expected 1
  $ malformed "Constructor W.mk of type W has scalar fields and 255 \
  > object fields; at most 254 object fields are supported" "$ret" \
  >   '(inductive "W" (ctor "W.mk" 0 255 0 1 (scalars (0 "UInt8"))))'
  exit 2
  Constructor W.mk of type W has scalar fields and 255 object fields; at most 254 object fields are supported
  exit 2
  Constructor W.mk of type W has scalar fields and 255 object fields; at most 254 object fields are supported
  $ malformed "Call to test expects 1 argument, got 2" \
  >   '(code (let 1 "v" "tobj" (fap "test" 0 0) (ret 1)))'
  exit 2
  Call to test expects 1 argument, got 2
  exit 2
  Call to test expects 1 argument, got 2
  $ malformed "Partial application of test to 1 argument" \
  >   '(code (let 1 "v" "tobj" (pap "test" 0) (ret 1)))'
  exit 2
  Partial application of test to 1 argument
  exit 2
  Partial application of test to 1 argument
  $ malformed "Second alternative for T.a in this match" \
  >   '(code (cases 0 "T" (alt "T.a" (ret 0)) (alt "T.a" (ret 0))))'
  exit 2
  Second alternative for T.a in this match
  exit 2
  Second alternative for T.a in this match
  $ malformed "Alternative T.c is a constructor of U, not of T" \
  >   '(code (cases 0 "T" (alt "T.c" (ret 0))))' \
  >   '(inductive "U" (ctor "T.c" 0 0 0 0 (scalars)))'
  exit 2
  Alternative T.c is a constructor of U, not of T
  exit 2
  Alternative T.c is a constructor of U, not of T
  $ malformed "Second default in this match" \
  >   '(code (cases 0 "T" (default (ret 0)) (default (ret 0))))'
  exit 2
  Second default in this match
  exit 2
  Second default in this match
  $ malformed "Unknown type Typo: not in the file" \
  >   '(code (cases 0 "Typo" (alt "T.a" (ret 0))))'
  exit 2
  Unknown type Typo: not in the file
  exit 2
  Unknown type Typo: not in the file
  $ malformed "Unknown constructor T.z: no type of the file has it" \
  >   '(code (let 1 "v" "tobj" (mk "T.z") (ret 1)))'
  exit 2
  Unknown constructor T.z: no type of the file has it
  exit 2
  Unknown constructor T.z: no type of the file has it
  $ malformed \
  >   "The initialiser act must take one parameter (the IO world); it has 2" \
  >   "$ret" '(decl "act" dep ((0 "a" "tobj")(1 "b" "tobj")) "tobj" (noloc)
  >  default (code (ret 0)))
  > (decl "x" dep () "tobj" (noloc) default (init "act"))'
  exit 2
  The initialiser act must take one parameter (the IO world); it has 2
  exit 2
  The initialiser act must take one parameter (the IO world); it has 2
