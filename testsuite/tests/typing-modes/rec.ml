(* TEST
 oxpect;
*)

(* for entirely-function definitions, they will share the same mode that can be
   at any mode *)
let te (x @ local) =
    let use_portable (_ @ portable) = () in
    let rec foo x' y =
        use_portable bar;
        bar x y
    and bar x' y =
        use_portable foo;
        foo x y
    in
    use_portable bar;
    use_portable foo;
    ()
[%%expect.type {|
val te : 'a @ local portable -> unit
|}]

(* for mixed definitions, they will still share the same mode, but the locality
   must be global. *)

let te (x @ local) =
    let rec foo x' y =
        bar x y
    and bar x' y =
        foo x y
    and baz = "hello"
    in
    ()
[%%expect.warn {|
File "_", line 1, characters 12-15:
Warning 26 [unused-var]: unused variable foo.
File "_", line 3, characters 8-11:
Warning 26 [unused-var]: unused variable bar.
File "_", line 5, characters 8-11:
Warning 26 [unused-var]: unused variable baz.
|}]
[%%expect.error {|
File "_", line 2, characters 12-13:
Error: The value x is local to the parent region
       but is expected to be global
         because it is used inside the function at file "<phrase_1>", lines 1-2, characters 16-15
         which is expected to be global.
|}]
[%%expect.type {|
|}]

(* for mixed definitions, the other axes are not constrained. *)
let te (x) =
    let use_portable (_ @ portable) = () in
    let rec foo x' y =
        use_portable bar;
        bar x y
    and bar x' y =
        use_portable foo;
        foo x y
    and baz = "hello"
    in
    use_portable bar;
    use_portable foo;
    use_portable baz;
    ()
[%%expect.type {|
val te : 'a @ portable -> unit
|}]
