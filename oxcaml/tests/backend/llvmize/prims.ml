(* Primitives and external calls *)

module Float32_bits = struct
  external float32_of_bits : int32 -> float32
    = "caml_float32_of_bits_bytecode" "caml_float32_of_bits"
  [@@unboxed] [@@noalloc] [@@builtin]

  external float32_to_bits : float32 -> int32
    = "caml_float32_to_bits_bytecode" "caml_float32_to_bits"
  [@@unboxed] [@@noalloc] [@@builtin]

  let[@inline never] [@local never] to_bits x = float32_to_bits x

  let[@inline never] [@local never] of_bits b = float32_of_bits b

  let[@inline never] [@local never] select c x y =
    float32_of_bits (if c then float32_to_bits x else float32_to_bits y)
end

module Nothing_return = struct
  (* A call that never returns can be followed by a return of its result, whose
     register type differs from the function's (unboxed float) result type. *)

  type nothing = |

  external box_float : float# -> float = "%box_float"

  external unbox_float : float -> float# = "%unbox_float"

  let[@inline never] [@local never] fail () : nothing = failwith "fail"

  let[@inline never] [@local never] get (o : float option) : float# =
    match o with
    | Some x -> unbox_float x
    | None -> ( match fail () [@nontail] with _ -> .)

  let[@inline never] [@local never] get_boxed o = box_float (get o)
end

module Domain_state = struct
  (* The primitives that read fields of the domain state *)

  external dls_get : unit -> Obj.t = "%dls_get"

  external tls_get : unit -> Obj.t = "%tls_get"

  external domain_index : unit -> int# = "%domain_index"

  external tag_int : int# -> int = "%tag_int"

  external thread_self_id : unit -> int = "%thread_self_id"

  let[@inline never] [@local never] dls () = dls_get ()

  let[@inline never] [@local never] tls () = tls_get ()

  let[@inline never] [@local never] index () = tag_int (domain_index ())

  let[@inline never] [@local never] self_id () = thread_self_id ()
end

module Noalloc = struct
  (* Calls to noalloc C functions, which are called directly. *)

  external add : (int[@untagged]) -> (int[@untagged]) -> (int[@untagged])
    = "" "noalloc_add"
  [@@noalloc]

  external scale : (float[@unboxed]) -> (int[@untagged]) -> (float[@unboxed])
    = "" "noalloc_scale"
  [@@noalloc]

  external sum8 :
    (int[@untagged]) ->
    (int[@untagged]) ->
    (int[@untagged]) ->
    (int[@untagged]) ->
    (int[@untagged]) ->
    (int[@untagged]) ->
    (int[@untagged]) ->
    (int[@untagged]) ->
    (int[@untagged]) = "" "noalloc_sum8"
  [@@noalloc]

  (* Fat pointers are passed to C as [base + offset]. *)

  external fill :
    (#(bytes * int64_u)[@fat_ptr]) ->
    (int[@untagged]) ->
    (int[@untagged]) ->
    unit = "" "noalloc_fill"
  [@@noalloc]

  (* The offset of the third fat pointer is passed on the stack. *)
  external sum3 :
    (#(bytes * int64_u)[@fat_ptr]) ->
    int64_u ->
    (#(bytes * int64_u)[@fat_ptr]) ->
    int64_u ->
    (#(bytes * int64_u)[@fat_ptr]) ->
    (int[@untagged]) = "" "noalloc_sum3"
  [@@noalloc]

  let[@inline never] [@local never] call_add x y = add x y

  let[@inline never] [@local never] call_scale x n = scale x n

  let[@inline never] [@local never] call_sum8 () = sum8 1 2 3 4 5 6 7 8

  let[@inline never] [@local never] call_fill b = fill #(b, #1L) (Char.code 'x') 2

  let[@inline never] [@local never] call_sum3 p q r =
    sum3 #(p, #1L) #3L #(q, #2L) #5L #(r, #0L)

  (* Allocating in the loop moves [b] out of the minor heap, so the pointer passed
     to C must be computed from the relocated base. *)
  let[@inline never] [@local never] fill_loop b =
    for i = 0 to 100_000 do
      ignore (Sys.opaque_identity (ref i));
      fill #(b, #2L) (Char.code 'y') 1
    done
end
