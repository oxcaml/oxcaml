(* TEST
    expect;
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
[%%expect{|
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


module M = struct
    let x = ref 42

    let foo () = x := 24
    let bar () = let _  = foo in ()
    let (baz @ portable) () = let _ = bar in ()
end
[%%expect{|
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

module M : sig
    val baz : unit -> unit @@ portable
end = struct
    let x = ref 42

    let foo () = x := 24
    let bar () = let _  = foo in ()
    let baz () = let _ = bar in ()
end
[%%expect{|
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

(* Values projected out of modules *)

module type S = sig
    val f : unit -> unit
    module N : sig
        val g : unit -> unit
    end
end
[%%expect{|
module type S =
  sig val f : unit -> unit module N : sig val g : unit -> unit end end
|}]

module F (M : S) = struct
    let (foo @ portable) () = M.f ()
end
[%%expect{|
Line 2, characters 30-33:
2 |     let (foo @ portable) () = M.f ()
                                  ^^^
Error: The value "M.f" is "nonportable"
         because it is the value "f" in the structure at line 2, characters 30-31
         which is "nonportable".
       However, the value "M.f" highlighted is expected to be "portable"
         because it is used inside the function at line 2, characters 25-36
         which is expected to be "portable".
|}]

(* CR-soon zqian: the following is missing the hint that [N] is in [M]. *)
module F (M : S) = struct
    let (foo @ portable) () = M.N.g ()
end
[%%expect{|
Line 2, characters 30-35:
2 |     let (foo @ portable) () = M.N.g ()
                                  ^^^^^
Error: The value "M.N.g" is "nonportable"
         because it is the value "g" in the structure at line 2, characters 30-33
         which is "nonportable".
       However, the value "M.N.g" highlighted is expected to be "portable"
         because it is used inside the function at line 2, characters 25-38
         which is expected to be "portable".
|}]

(* CR-soon zqian: the following is missing the hint that [f] is in [M]. *)
module F (M : S) = struct
    open M
    let (foo @ portable) () = f ()
end
[%%expect{|
Line 3, characters 30-31:
3 |     let (foo @ portable) () = f ()
                                  ^
Error: The value "f" is "nonportable"
       but is expected to be "portable"
         because it is used inside the function at line 3, characters 25-34
         which is expected to be "portable".
|}]

module F (M : S) = struct
    include M
    let (foo @ portable) () = f ()
end
[%%expect{|
Line 3, characters 30-31:
3 |     let (foo @ portable) () = f ()
                                  ^
Error: The value "f" is "nonportable"
         because it is the value "f" in the structure at line 2, characters 12-13
         which is "nonportable".
       However, the value "f" highlighted is expected to be "portable"
         because it is used inside the function at line 3, characters 25-34
         which is expected to be "portable".
|}]

module F (M : S) = struct
    include M
    let (foo @ portable) () = N.g ()
end
[%%expect{|
Line 3, characters 30-33:
3 |     let (foo @ portable) () = N.g ()
                                  ^^^
Error: The value "N.g" is "nonportable"
         because it is the value "g" in the structure at line 3, characters 30-31
         which is "nonportable"
         because it is the module "N" in the structure at line 2, characters 12-13
         which is "nonportable".
       However, the value "N.g" highlighted is expected to be "portable"
         because it is used inside the function at line 3, characters 25-36
         which is expected to be "portable".
|}]

module F (M : S) (G : S -> S) = struct
    open G(M)
    let (foo @ portable) () = f ()
end
[%%expect{|
Line 3, characters 30-31:
3 |     let (foo @ portable) () = f ()
                                  ^
Error: The value "f" is "nonportable"
         because it is the value "f" in the structure at line 2, characters 9-13
         which is "nonportable".
       However, the value "f" highlighted is expected to be "portable"
         because it is used inside the function at line 3, characters 25-34
         which is expected to be "portable".
|}]
