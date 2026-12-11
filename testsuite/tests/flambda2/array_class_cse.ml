(* TEST
 compile_only = "true";
 flambda2;
 setup-ocamlopt.byte-build-env;
 ocamlopt.byte with dump-simplify;
 check-fexpr-dump;
*)

[@@@ocaml.flambda_o3]

(* Loads from one immutable array that expect elements of different classes
   share a CSE equation: the load in the [Int] branch is replaced by the one
   before the match. *)

external unsafe_get : ('a : value mod non_float). 'a iarray -> int -> 'a
  = "%array_unsafe_get"

external ( + ) : int -> int -> int = "%addint"

type (_ : value mod non_float) wit =
  | Int : int wit
  | Other : _ wit

let load (type a : value mod non_float) (w : a wit) (arr : a iarray) i =
  (* The elements of [arr] are any non-null values here, *)
  let x = unsafe_get arr i in
  match w with
  | Int ->
    (* and tagged integers here. *)
    x + unsafe_get arr i
  | Other -> 0
