(* TEST
    oxpect;
*)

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
[%%expect.warn {|
File "_", line 8, characters 9-12:
Warning 26 [unused-var]: unused variable baz.
|}]
[%%expect.error {|
File "_", line 9, characters 16-19:
Error: The value bar is nonportable
         because it closes over the value foo at file "<phrase_0>", line 6, characters 17-20
         which is nonportable
         because it contains a usage (of the value x at file "<phrase_0>", line 3, characters 8-9)
         which is expected to be uncontended.
       However, the value bar highlighted is expected to be portable
         because it is used inside the function at file "<phrase_0>", lines 8-9, characters 25-25
         which is expected to be portable.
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
File "_", line 5, characters 38-41:
Error: The value bar is nonportable
         because it closes over the value foo at file "<phrase_1>", line 4, characters 26-29
         which is nonportable
         because it contains a usage (of the value x at file "<phrase_1>", line 3, characters 17-18)
         which is expected to be uncontended.
       However, the value bar highlighted is expected to be portable
         because it is used inside the function at file "<phrase_1>", line 5, characters 25-47
         which is expected to be portable.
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
File "_", lines 2-8, characters 6-3:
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
       The first is nonportable
         because it closes over the value bar at file "<phrase_2>", line 7, characters 25-28
         which is nonportable
         because it closes over the value foo at file "<phrase_2>", line 6, characters 26-29
         which is nonportable
         because it contains a usage (of the value x at file "<phrase_2>", line 5, characters 17-18)
         which is expected to be uncontended.
       However, the second is portable.
       File "<phrase_2>", line 1, characters 4-38: Expected declaration
       File "<phrase_2>", line 7, characters 8-11: Actual declaration
|}]
[%%expect.type {|
|}]
