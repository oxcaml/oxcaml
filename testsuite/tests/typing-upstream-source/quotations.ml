(* TEST
 flags = "-extension-universe no_extensions -syntax-quotations";
*)

(* Upstream OCaml has no quotation syntax, so [$] and the quotation brackets
   are read as upstream reads them, whatever [-syntax-quotations] says. *)
let ( $ ) f x = f x
let () = if [] <[1] && [1]>[] then print_endline $ "ok"
