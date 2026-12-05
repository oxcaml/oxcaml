(* TEST
    flags+="-extension mode_alpha";
   oxpect;
*)

(* From testsuite/tests/typing-modes/module.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

let portable_use : 'a @ portable -> unit = fun _ -> ()
[%%expect.type {|
val portable_use : 'a @ portable -> unit
|}]

module type S = sig val x : 'a -> unit end
[%%expect.type {|
module type S = sig val x : 'a -> unit end
|}]

module type SL = sig type 'a t end
[%%expect.type {|
module type SL = sig type 'a t end
|}]

module M = struct
    type 'a t = int
    let x _ = ()
end
[%%expect.type {|
module M : sig type 'a t = int val x : 'a -> unit end
|}]
let (foo @ nonportable) () = ()
[%%expect.type {|
val foo : unit -> unit @@ stateless nonportable
|}]
module F (X : S) = struct
    type t = int
    let x = X.x
    let _ = foo
end
[%%expect.type {|
module F : functor (X : S) -> sig type t = int val x : 'a -> unit end
|}]


let u =
    let foo () =
        let module X = struct
            let x _ = ()
        end
        in
        let module R = F(X) in
        ()
    in
    portable_use foo
[%%expect.error {|
File "_", line 9, characters 17-20:
Error: This value is nonportable
         because it closes over the module F at file "<phrase_6>", line 6, characters 23-24
         which is nonportable
         because it closes over the value foo at file "<phrase_5>", line 3, characters 12-15
         which is nonportable.
       However, the highlighted expression is expected to be portable.
|}]


let foo () =
    let bar () =
        let module _ : sig
            open M
        end = struct end
        in
        ()
    in
    let _ = (bar : _ @ portable) in
    ()
[%%expect.type {|
val foo : unit -> unit
|}]


module type Empty = sig end
[%%expect.type {|
module type Empty = sig end
|}]


let _ =
    let module F (X : Empty) = struct end in
    let module M @ local = struct end in
    let module _ = F(M) in
    ()
[%%expect.error {|
File "_", line 3, characters 19-23:
Error: Modules do not match: sig end @ local is not included in
       Empty @ global
     Got local but expected global.
|}]


let use_unique : 'a @ unique -> unit = fun _ -> ()
[%%expect.type {|
val use_unique : 'a @ unique -> unit
|}]

(* Functors are [many], and can't close over unique values*)

let foo (x @ unique) =
  let module Foo (_ : sig end) = struct
    let () = use_unique x
  end in
  let module _ = Foo(struct end) in
  ()
[%%expect.error {|
File "_", line 2, characters 24-25:
Error: This value is aliased but used as unique.
Hint: This value comes from outside the current module or class.
|}]


