(* TEST
   modules = "external_out_of_heap_stubs.c";
   flambda2;
   {
     native;
   } {
     flags = "-O3";
     native;
   } {
     flags = "-Oclassic";
     native;
   } {
     bytecode;
   }
*)

(* Regression test for the miscompilation of [value mod external_] (and
   [value mod external64]) values holding non-null out-of-heap blocks.

   Non-null values of kind [value mod external_] are allowed to be
   pointers to out-of-heap blocks with a well-formed header marked
   out-of-heap (see [Caml_out_of_heap_header] in runtime/caml/mlvalues.h
   and runtime/caml/address_class.h). In particular, such a pointer has
   bit 0 = 0, i.e. it is NOT an immediate.

   On the affected compilers, [value_kind_of_scannable_jkind]
   (typing/typeopt.ml) returns [Pintval] for scannable types with
   externality <= external64, which Flambda2 maps to non-null
   [Tagged_immediate] parameters (flambda_kind.ml), seeded with
   [any_tagged_immediate_non_null] (more_type_creators.ml). The compiler
   then assumes bit 0 = 1 for these values even though it is 0 at
   runtime, miscompiling e.g. [Obj.is_int], [Obj.tag] and [Obj.field] on
   them, and treating the block branch of a test on [Obj.is_int] as
   unreachable, and specializing polymorphic comparison on them to
   integer comparison.

   This test checks that a non-null out-of-heap block of kind
   [value mod external_] (and [value mod external64]) keeps behaving
   like a block: [Obj.is_int] returns false, [Obj.tag] and [Obj.field]
   read the actual header and field, a branch on [Obj.is_int] takes the
   block branch, polymorphic comparison compares the blocks
   structurally, the value survives minor and full major GC, and a
   genuine tagged immediate inhabitant of the same kind still behaves
   like an immediate. *)

type t : value mod external_
type t64 : value mod external64

external get_block : unit -> t = "external_out_of_heap_test_get_block"
external get_block2 : unit -> t = "external_out_of_heap_test_get_block2"
external get_immediate : unit -> t = "external_out_of_heap_test_get_immediate"
external get_block64 : unit -> t64 = "external_out_of_heap_test_get_block"
external get_immediate64 : unit -> t64
  = "external_out_of_heap_test_get_immediate"
external read_tag : t -> int = "external_out_of_heap_test_read_tag"
external read_field : t -> int = "external_out_of_heap_test_read_field"
external read_tag64 : t64 -> int = "external_out_of_heap_test_read_tag"
external read_field64 : t64 -> int = "external_out_of_heap_test_read_field"

(* [Obj.repr] lowers to [Opaque_identity], so also apply [%obj_is_int] directly
   to parameters of kind [value mod external_] / [value mod external64] to
   exercise Flambda 2's [Is_int] simplification directly. *)
external direct_is_int : 'a -> bool = "%obj_is_int"

let[@inline never] direct_is_int_of (x : t) : bool = direct_is_int x

let[@inline never] branch_on_direct_is_int (x : t) : int =
  if direct_is_int x then -1 else (Obj.obj (Obj.field (Obj.repr x) 0) : int)

let[@inline never] direct_is_int_of64 (x : t64) : bool = direct_is_int x

let[@inline never] branch_on_direct_is_int64 (x : t64) : int =
  if direct_is_int x then -1 else (Obj.obj (Obj.field (Obj.repr x) 0) : int)

let[@inline never] is_int_of (x : t) : bool =
  Obj.is_int (Obj.repr x)

let[@inline never] branch_on_is_int (x : t) : int =
  if Obj.is_int (Obj.repr x) then
    -1  (* wrong branch for a block *)
  else
    read_field x

let[@inline never] tag_of (x : t) : int =
  Obj.tag (Obj.repr x)

let[@inline never] field_of (x : t) : int =
  read_field x

let[@inline never] is_int_of64 (x : t64) : bool =
  Obj.is_int (Obj.repr x)

let[@inline never] branch_on_is_int64 (x : t64) : int =
  if Obj.is_int (Obj.repr x) then
    -1  (* wrong branch for a block *)
  else
    read_field64 x

let[@inline never] tag_of64 (x : t64) : int =
  Obj.tag (Obj.repr x)

let[@inline never] field_of64 (x : t64) : int =
  read_field64 x

let[@inline never] is_int_of_immediate (x : t) : bool =
  Obj.is_int (Obj.repr x)

let[@inline never] is_int_of_immediate64 (x : t64) : bool =
  Obj.is_int (Obj.repr x)

let[@inline never] survive_gc (x : t) : int =
  Gc.minor ();
  Gc.full_major ();
  read_field x

let[@inline never] survive_gc64 (x : t64) : int =
  Gc.minor ();
  Gc.full_major ();
  read_field64 x

(* Polymorphic compare on two out-of-heap blocks with the same field
   compares the blocks structurally, so it must find them equal. On the
   affected compilers it was specialized to integer comparison, which
   compares the pointers and finds them different. *)

let[@inline never] compare_blocks (x : t) (y : t) : int =
  compare x y

let check_int name ~expect (actual : int) =
  if expect = actual then
    Printf.printf "%s: ok\n" name
  else
    Printf.printf "%s: FAILED (got %d, expected %d)\n" name actual expect

let check_bool name ~expect (actual : bool) =
  if expect = actual then
    Printf.printf "%s: ok\n" name
  else
    Printf.printf "%s: FAILED (got %b, expected %b)\n" name actual expect

let () =
  (* The out-of-heap block inhabitants. *)
  let block = get_block () in
  check_bool "t block, Obj.is_int (Obj.repr x) is false" ~expect:false
    (is_int_of block);
  check_bool "t block, %obj_is_int is false" ~expect:false
    (direct_is_int_of block);
  check_int "t block, branch on Obj.is_int takes the block branch" ~expect:42
    (branch_on_is_int block);
  check_int "t block, branch on %obj_is_int reads Obj.field 0" ~expect:42
    (branch_on_direct_is_int block);
  check_int "t block, Obj.tag (Obj.repr x) is the header tag" ~expect:0
    (tag_of block);
  check_int "t block, field 0 is 42" ~expect:42 (field_of block);
  check_int "t block, survives Gc.minor and Gc.full_major" ~expect:42
    (survive_gc block);
  check_int "t block, polymorphic compare of equal blocks is 0" ~expect:0
    (compare_blocks block (get_block ()));
  check_bool "t block, equal blocks are =" ~expect:true (block = get_block ());
  check_bool "t block, two distinct equal blocks are =" ~expect:true
    (block = get_block2 ());
  check_int "t block, polymorphic compare of two distinct equal blocks is 0"
    ~expect:0 (compare_blocks block (get_block2 ()));

  (* The tagged immediate inhabitant of the same kind. *)
  let tagged = get_immediate () in
  check_bool "t immediate, Obj.is_int (Obj.repr x) is true" ~expect:true
    (is_int_of_immediate tagged);
  check_bool "t immediate, %obj_is_int is true" ~expect:true
    (direct_is_int_of tagged);

  (* The same for value mod external64. *)
  let block64 = get_block64 () in
  check_bool "t64 block, Obj.is_int (Obj.repr x) is false" ~expect:false
    (is_int_of64 block64);
  check_bool "t64 block, %obj_is_int is false" ~expect:false
    (direct_is_int_of64 block64);
  check_int "t64 block, branch on Obj.is_int takes the block branch" ~expect:42
    (branch_on_is_int64 block64);
  check_int "t64 block, branch on %obj_is_int reads Obj.field 0" ~expect:42
    (branch_on_direct_is_int64 block64);
  check_int "t64 block, Obj.tag (Obj.repr x) is the header tag" ~expect:0
    (tag_of64 block64);
  check_int "t64 block, field 0 is 42" ~expect:42 (field_of64 block64);
  check_int "t64 block, survives Gc.minor and Gc.full_major" ~expect:42
    (survive_gc64 block64);
  let tagged64 = get_immediate64 () in
  check_bool "t64 immediate, Obj.is_int (Obj.repr x) is true" ~expect:true
    (is_int_of_immediate64 tagged64);
  check_bool "t64 immediate, %obj_is_int is true" ~expect:true
    (direct_is_int_of64 tagged64)
