(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]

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
[%%expect.error {|
Line 3, characters 12-13:
3 |         bar x y
                ^
Error: The value "x" is "local" to the parent region
       but is expected to be "global"
         because it is used inside the function at lines 2-3, characters 16-15
         which is expected to be "global".
|}]
[%%expect.warn {|
Line 2, characters 12-15:
2 |     let rec foo x' y =
                ^^^
Warning 26 [unused-var]: unused variable "foo".

Line 4, characters 8-11:
4 |     and bar x' y =
            ^^^
Warning 26 [unused-var]: unused variable "bar".

Line 6, characters 8-11:
6 |     and baz = "hello"
            ^^^
Warning 26 [unused-var]: unused variable "baz".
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
