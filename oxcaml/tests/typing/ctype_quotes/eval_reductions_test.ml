(* [<[t]> eval] reductions on type formers that we found no source program
   to put directly under an eval: [Tmod] and [Tof_kind] are only built by
   kind computations (with-bounds of GADTs, kinds of polymorphic types), by
   substituting for type variables that occur spliced in quotations. We
   build the types by hand and expand them with [Ctype.expand_head]. *)

open Types

(* Link the printers that [Jkind] calls through references. *)
let () = ignore Printtyp.type_expr

let env = Lazy.force Env.initial

let is_int ty =
  match get_desc ty with
  | Tconstr (p, [], _) -> Path.same p Predef.path_int
  | _ -> false

(* [<[t mod b]> eval] reduces to [<[t]> eval mod b]: mode bounds are
   preserved, and the eval moves under [mod]. *)
let () =
  let bounds = (Jkind.Builtin.immutable_data ~why:Boxed).jkind.mod_bounds in
  let ty =
    Btype.newgenty
      (Tquote_eval (Btype.newgenty (Tmod (Predef.type_int, bounds))))
  in
  match get_desc (Ctype.expand_head env ty) with
  | Tmod (inner, bounds') ->
    Printf.printf "<[int mod b]> eval: head is mod, same bounds: %b\n"
      (bounds' == bounds);
    Printf.printf "<[int mod b]> eval: under mod, <[int]> eval = int: %b\n"
      (is_int (Ctype.expand_head env inner))
  | _ -> print_endline "<[int mod b]> eval: head is not mod"

(* [<[(type : k)]> eval] does not reduce: [expand_head] returns it as is. *)
let () =
  let of_kind =
    Btype.newgenty (Tof_kind (Jkind.Builtin.value ~why:Boxed))
  in
  let ty = Btype.newgenty (Tquote_eval of_kind) in
  Printf.printf "<[(type : value)]> eval: unchanged: %b\n"
    (eq_type (Ctype.expand_head env ty) ty)
