(* TEST
 flags = "-O3 -dcmm-check-machtypes";
 native;
*)

(* Values whose class changes without a cast in Cmm. The types of words are
   checked for all of this code: see [Cmm_invariants.check_machtypes]. *)

(* A branch guarded by a test that the value is a tagged integer *)

type shape =
  | Empty
  | Point
  | Named of string

let name_length = function Empty -> 0 | Point -> 1 | Named name -> String.length name

let[@inline never] int_or_length (x : Obj.t) : int =
  if Obj.is_int x then (Obj.obj x : int) + 1 else String.length (Obj.obj x)

let[@inline never] or_default (x : int or_null) = match x with Null -> -1 | This n -> n

(* A GADT that refines the type of a result, and of a field *)

type _ ty =
  | Int : int ty
  | String : string ty
  | Float : float ty

let[@inline never] default : type a. a ty -> a = function
  | Int -> 0
  | String -> "default"
  | Float -> 0.5

type 'a cell =
  { ty : 'a ty;
    mutable contents : 'a
  }

let[@inline never] bump : type a. a cell -> unit =
 fun cell ->
  match cell.ty with
  | Int -> cell.contents <- cell.contents + 1
  | String -> cell.contents <- cell.contents ^ "!"
  | Float -> cell.contents <- cell.contents +. 1.

(* The result of a polymorphic function, used as an integer *)

let[@inline never] id x = x

let[@inline never] first (x, _) = x

(* [Obj.magic] between types of values *)

let[@inline never] list_of_int (n : int) : string list = Obj.magic n

let[@inline never] int_of_option (x : string option) : int = Obj.magic x

(* The result of a C function, whose class is not known, as an element of an
   array that the GC does not scan *)

external domain_index : unit -> int = "caml_ml_domain_index"

let[@inline never] index_and_five () = [| #(domain_index (), 5) |]

external get : ('a : any mod separable). 'a array -> int -> 'a
  = "%array_safe_get"
[@@layout_poly]

let () =
  Printf.printf "%d %d %d\n" (name_length Empty) (name_length Point)
    (name_length (Named "abc"));
  Printf.printf "%d %d\n" (int_or_length (Obj.repr 41)) (int_or_length (Obj.repr "abcd"));
  Printf.printf "%d %d\n" (or_default Null) (or_default (This 5));
  Printf.printf "%d %s %g\n" (default Int) (default String) (default Float);
  let int_cell = { ty = Int; contents = 1 } in
  let string_cell = { ty = String; contents = "a" } in
  let float_cell = { ty = Float; contents = 1.5 } in
  bump int_cell;
  bump string_cell;
  bump float_cell;
  Printf.printf "%d %s %g\n" int_cell.contents string_cell.contents
    float_cell.contents;
  Printf.printf "%d %d\n" (id 1 + 1) (first (2, "x") + 1);
  Printf.printf "%b %d\n"
    (match list_of_int 0 with [] -> true | _ :: _ -> false)
    (int_of_option None);
  let #(index, five) = get (index_and_five ()) 0 in
  Printf.printf "%d %d\n" index five
