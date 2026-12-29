(* TEST
 flags = "-w @51@71";
 { bytecode; }
 { native; }
 { jsir; }
*)

(* Regression test: destination-passing style accounts for mixed block
   reordering on JSIR. *)
type t = Nil | Cons of float# * t

let[@tail_mod_cons] rec copy = function
  | Nil -> Nil
  | Cons (x, xs) -> Cons (x, (copy [@tailcall]) xs)

let () =
  let xs = Sys.opaque_identity (Cons (#1.5, Cons (#2.5, Nil))) in
  match copy xs with
  | Cons (#1.5, Cons (#2.5, Nil)) -> ()
  | _ -> assert false
