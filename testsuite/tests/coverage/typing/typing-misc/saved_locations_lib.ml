(* Saved with [-no-keep-locs] and with [-keep-docs] by [saved_locations.ml].
   The attributes are those of documentation. *)
type t = A | B [@@doc "x"] [@@text "y"] [@@ocaml.text "z"]
let x : int = 1 [@@doc "x"] [@@text "y"] [@@ocaml.text "z"]
let f (local_ y) = y
type u = U [@@deprecated "use t"]
