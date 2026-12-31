(* TEST
 modules = "off_heap_imm_read_stubs.c";
 flambda2;
 native;
*)

(* Memory outside the OCaml heap can be released once it has been read, even if
   its contents never change before that. So a read with one of the "_imm"
   primitives must not be moved past later operations. *)

type nothing = |

external get_ext_ptr_imm
  : ('a : any).
  int64_u -> 'a
  = "%unsafe_get_ext_ptr_imm"
[@@layout_poly]

external get_ptr_imm
  : ('a : any).
  #(nothing or_null * int64_u) -> 'a
  = "%unsafe_get_ptr_imm"
[@@layout_poly]

external addr_of_ptr
  : ('a : any).
  #(nothing or_null * int64_u) -> 'a addr_imm
  = "%identity"

external box : int64_u -> int64 = "%box_int64"

external acquire : unit -> int64_u = "" "test_acquire"

external release : unit -> int = "" "test_release"

type t =
  { released : int;
    contents : int64_u
  }

let[@inline never] ext_ptr p =
  let contents : int64_u = get_ext_ptr_imm p in
  let released = release () in
  { released; contents }

let[@inline never] null_base p =
  let contents : int64_u = get_ptr_imm #(Null, p) in
  let released = release () in
  { released; contents }

let[@inline never] pattern (addr_imm_ (contents : int64_u)) =
  let released = release () in
  { released; contents }

(* The value read is only needed on one branch. *)
let[@inline never] one_branch p b =
  let contents : int64_u = get_ext_ptr_imm p in
  let released = release () in
  if b then released, box contents, box contents else released, 0L, 0L

let () =
  let t = ext_ptr (acquire ()) in
  Printf.printf "ext_ptr: %Ld\n" (box t.contents);
  let t = null_base (acquire ()) in
  Printf.printf "null_base: %Ld\n" (box t.contents);
  let t = pattern (addr_of_ptr #(Null, acquire ())) in
  Printf.printf "pattern: %Ld\n" (box t.contents);
  let _, contents, _ = one_branch (acquire ()) (Sys.opaque_identity true) in
  Printf.printf "one_branch: %Ld\n" contents
