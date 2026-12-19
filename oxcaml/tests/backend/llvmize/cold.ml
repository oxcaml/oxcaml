(* Cold functions are in the text section with the rest of the module's code,
   where the runtime looks for code, e.g. to marshal closures. *)

let[@cold] cold x = x + 1
