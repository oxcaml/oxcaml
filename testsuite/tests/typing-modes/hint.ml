(* TEST
    oxpect;
*)
[@@@oxpect.stop_after "lambda"]

let test () =
    let x = ref 42 in
    let foo () =
        x := 24
    in
    let bar () =
        let _  = foo in ()
    in
    let (baz @ portable) () =
        let _ = bar in ()
    in
    ()
[%%expect.error {|
Line 10, characters 16-19:
10 |         let _ = bar in ()
                     ^^^
Error: The value "bar" is "nonportable"
         because it closes over the value "foo" at line 7, characters 17-20
         which is "nonportable"
         because it contains a usage (of the value "x" at line 4, characters 8-9)
         which is expected to be "uncontended".
       However, the value "bar" highlighted is expected to be "portable"
         because it is used inside the function at lines 9-10, characters 25-25
         which is expected to be "portable".
|}]
[%%expect.warn {|
Line 9, characters 9-12:
9 |     let (baz @ portable) () =
             ^^^
Warning 26 [unused-var]: unused variable "baz".
|}]
[%%expect.type {|
|}]


module M = struct
    let x = ref 42

    let foo () = x := 24
    let bar () = let _  = foo in ()
    let (baz @ portable) () = let _ = bar in ()
end
[%%expect.error {|
Line 6, characters 38-41:
6 |     let (baz @ portable) () = let _ = bar in ()
                                          ^^^
Error: The value "bar" is "nonportable"
         because it closes over the value "foo" at line 5, characters 26-29
         which is "nonportable"
         because it contains a usage (of the value "x" at line 4, characters 17-18)
         which is expected to be "uncontended".
       However, the value "bar" highlighted is expected to be "portable"
         because it is used inside the function at line 6, characters 25-47
         which is expected to be "portable".
|}]
[%%expect.type {|
|}]

module M : sig
    val baz : unit -> unit @@ portable
end = struct
    let x = ref 42

    let foo () = x := 24
    let bar () = let _  = foo in ()
    let baz () = let _ = bar in ()
end
[%%expect.error {|
Lines 3-9, characters 6-3:
3 | ......struct
4 |     let x = ref 42
5 |
6 |     let foo () = x := 24
7 |     let bar () = let _  = foo in ()
8 |     let baz () = let _ = bar in ()
9 | end
Error: Signature mismatch:
       Modules do not match:
         sig
           val x : int ref
           val foo : unit -> unit
           val bar : unit -> unit
           val baz : unit -> unit
         end @ nonportable
       is not included in
         sig val baz : unit -> unit @@ portable end @ nonportable
       Values do not match:
         val baz : unit -> unit (* in a structure at nonportable *)
       is not included in
         val baz : unit -> unit @@ portable (* in a structure at nonportable *)
       The first is "nonportable"
         because it closes over the value "bar" at line 8, characters 25-28
         which is "nonportable"
         because it closes over the value "foo" at line 7, characters 26-29
         which is "nonportable"
         because it contains a usage (of the value "x" at line 6, characters 17-18)
         which is expected to be "uncontended".
       However, the second is "portable".
|}]
[%%expect.type {|
|}]
