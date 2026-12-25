(* The builtin stores an integer, not a float. *)
external store_float : nativeint_u -> float# -> unit
  = "" "caml_native_pointer_store_unboxed_int64"
  [@@noalloc] [@@builtin] [@@warning "-187"]
