(* TEST
 flags += "-extension mode_polymorphism_alpha -extension mode_polymorphism_printing -legacy-mode-syntax";
 oxpect;
*)

(* Ported from Leo White (AI)'s later tests:
   testsuite/tests/typing-mode-polymorphism/modules.ml (expect test): the items
   of it that reach code that no other test in stage 1 reaches, converted to
   oxpect. *)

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
  let l = local_ (ref 0) in
  let _ = M.v l in
  ()
[%%expect.type {|
val unpack_inferred_witness : unit @ 'm -> unit @ 'n
|}]
