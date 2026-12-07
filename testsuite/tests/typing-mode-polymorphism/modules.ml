(* TEST
 flags += "-extension mode_polymorphism_alpha -extension mode_polymorphism_printing";
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]

let use_portable (x @ portable) = x
[%%expect.type {|
val use_portable : 'a @ [< 'm & portable] -> 'a @ [> 'm]
|}]

module M = struct
  let id x = x
end
[%%expect.type {|
module M : sig val id : 'a @ [< 'm] -> 'a @ [> 'm] end
|}]

let a (x @ portable) = use_portable    (M.id x)
let b (x @ nonportable) = use_portable (M.id x)
[%%expect.error {|
Line 2, characters 39-47:
2 | let b (x @ nonportable) = use_portable (M.id x)
                                           ^^^^^^^^
Error: This value is "nonportable" but is expected to be "portable".
|}]
[%%expect.type {|
val a : 'a @ [< 'm & global portable] -> 'a @ [> 'm | dynamic]
|}]

module type S = sig
  type t

  val v : t
end
[%%expect.type {|
module type S = sig type t val v : t end
|}]

let make (type a) (x : a) : (module S with type t = a) =
  (module struct
    type t = a

    let v = x
  end)
[%%expect.type {|
val make :
  'a @ [< global many uncontended forkable unyielding read_write] ->
  (module S with type t = 'a) @ [> aliased nonportable stateful dynamic]
|}]

let unpack_inferred_witness () =
  let e = make (fun (y : int ref) -> y) in
  let module M = (val e) in
  let l = stack_ (ref 0) in
  let _ = M.v l in
  ()
[%%expect.type {|
val unpack_inferred_witness : unit @ 'm -> unit @ 'n
|}]

let unpack_annotated_witness () =
  let e : (module S with type t = int ref -> int ref) =
    make (fun y -> y)
  in
  let module M = (val e) in
  let l = stack_ (ref 0) in
  let _ = M.v l in
  ()
[%%expect.error {|
Line 7, characters 14-15:
7 |   let _ = M.v l in
                  ^
Error: This value is "local" but is expected to be "global".
|}]
[%%expect.type {|
|}]
