A string that an OxCaml client passes need not be valid UTF-8. Lean's
string functions, which are compiled from Lean, then still end: they used
not to when they searched backwards in a string whose first byte continues
a character, or stepped forwards over a string that ends inside an
encoding. What they return for such a string is not specified, except that
a byte that is not part of an encoding is read as the character A. A valid
string is read as before.

  $ cat > Anystrings.lean <<'END'
  > def codes (s : String) : List Nat := s.toList.map (·.toNat)
  > def backCode (s : String) : Nat := s.back.toNat
  > def afterTwo (s : String) : Nat := (s.drop 2).back.toNat
  > def reversed (s : String) : List Nat := s.revChars.toList.map (·.toNat)
  > def steps (s : String) : Nat := Id.run do
  >   let mut n := 0
  >   let mut p := s.startPos
  >   while h : p ≠ s.endPos do
  >     n := n + 1
  >     p := p.next h
  >   return n
  > def stepsBack (s : String) : Nat := Id.run do
  >   let mut n := 0
  >   let mut p := s.endPos
  >   while h : p ≠ s.startPos do
  >     n := n + 1
  >     p := p.prev h
  >   return n
  > def trimmed (s : String) : String :=
  >   (s.dropEndWhile Char.isWhitespace).toString
  > def afterPrefix (s t : String) : Nat := (s.dropPrefix t).back.toNat
  > def pieces (s t : String) : Nat := (s.splitOn t).length
  > END
  $ cat > anystrings_client.ml <<'END'
  > module A = Anystrings
  > let show n = Lean_types.Nat.to_string n
  > let shows l = String.concat "," (List.map show l)
  > let bytes s =
  >   String.concat "."
  >     (List.map
  >        (fun c -> string_of_int (Char.code c))
  >        (List.of_seq (String.to_seq s)))
  > let () =
  >   Lean_program.start ();
  >   List.iter
  >     (fun s ->
  >       Printf.printf "%s: %s; %s; %s\n" (bytes s) (shows (A.codes s))
  >         (show (A.back_code s)) (shows (A.reversed s));
  >       Printf.printf "  %s %s; %s; %s %s %s\n%!"
  >         (show (A.steps s)) (show (A.steps_back s)) (bytes (A.trimmed s))
  >         (show (A.after_two s))
  >         (show (A.after_prefix ("\xe2\x82\xac" ^ s) "\xe2\x82"))
  >         (show (A.pieces ("x" ^ s ^ "y" ^ s) s)))
  >     [ "\xff\xfe"; "\xf8\x88\x80\x80\x80"; "\x80\x80\x80"; "abc\xe2";
  >       "a\xf0\x9f"; "\xc0\x80"; "\xed\xa0\x80"; "\xf4\x90\x80\x80";
  >       "\xe2\x82\xac\xac "; "h\xc3\xa9 \xe2\x82\xac" ]
  > END
  $ ocamlopt_lean -O3 -I _lean -c Anystrings.lean
  $ ocamlopt_lean -O3 -I _lean Anystrings.cmx anystrings_client.ml \
  >   -o anystrings.exe
  $ cat > anystrings.expected <<'END'
  > 255.254: 65,65; 65; 65,65
  >   2 2; 255.254; 65 65 3
  > 248.136.128.128.128: 65,65,65,65,65; 65; 65,65,65,65,65
  >   5 5; 248.136.128.128.128; 65 65 3
  > 128.128.128: 65,65,65; 65; 65,65,65
  >   3 3; 128.128.128; 65 65 3
  > 97.98.99.226: 97,98,99,65; 65; 65,99,98,97
  >   4 4; 97.98.99.226; 65 65 3
  > 97.240.159: 97,65,65; 65; 65,65,97
  >   3 3; 97.240.159; 65 65 3
  > 192.128: 65,65; 65; 65,65
  >   2 2; 192.128; 65 65 3
  > 237.160.128: 65,65,65; 65; 65,65,65
  >   3 3; 237.160.128; 65 65 3
  > 244.144.128.128: 65,65,65,65; 65; 65,65,65,65
  >   4 4; 244.144.128.128; 65 65 3
  > 226.130.172.172.32: 8364,65,32; 32; 32,65,8364
  >   3 3; 226.130.172.172; 32 32 3
  > 104.195.169.32.226.130.172: 104,233,32,8364; 8364; 8364,32,233,104
  >   4 4; 104.195.169.32.226.130.172; 8364 8364 3
  > END
  $ ./anystrings.exe > anystrings.out
  $ diff anystrings.expected anystrings.out
