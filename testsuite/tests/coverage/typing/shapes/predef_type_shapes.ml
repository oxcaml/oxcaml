(* TEST
 native-compiler;
 arch_amd64;
 flags = "-g -gno-upstream-dwarf -extension simd_beta -ddebug-uid-tables";
 compile_only = "true";
 setup-ocamlopt.opt-build-env;
 ocamlopt.opt;
 check-ocamlopt.opt-output;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/shapes/predef_type_shapes.ml. *)

(* The type shape of a variable of a predefined type, used for its debugging
   information, is that predefined type, printed with the type's name. *)
let f
  (x0 : int array) (x1 : bytes) (x2 : char) (x3 : extension_constructor)
  (x4 : float) (x5 : float32) (x6 : floatarray) (x7 : int) (x8 : int8)
  (x9 : int16) (x10 : int32) (x11 : int64) (x12 : int lazy_t) (x13 : mask)
  (x14 : nativeint) (x15 : string) (x16 : exn) (x17 : int8x16)
  (x18 : int16x8) (x19 : int32x4) (x20 : int64x2) (x21 : float16x8)
  (x22 : float32x4) (x23 : float64x2) (x24 : int8x32) (x25 : int16x16)
  (x26 : int32x8) (x27 : int64x4) (x28 : float16x16) (x29 : float32x8)
  (x30 : float64x4) (x31 : int8x64) (x32 : int16x32) (x33 : int32x16)
  (x34 : int64x8) (x35 : float16x32) (x36 : float32x16) (x37 : float64x8)
  (x38 : int8x16#) (x39 : int16x8#) (x40 : int32x4#) (x41 : int64x2#)
  (x42 : float16x8#) (x43 : float32x4#) (x44 : float64x2#) (x45 : int8x32#)
  (x46 : int16x16#) (x47 : int32x8#) (x48 : int64x4#) (x49 : float16x16#)
  (x50 : float32x8#) (x51 : float64x4#) (x52 : int8x64#) (x53 : int16x32#)
  (x54 : int32x16#) (x55 : int64x8#) (x56 : float16x32#) (x57 : float32x16#)
  (x58 : float64x8#) (x59 : float#) (x60 : float32_u) (x61 : nativeint_u)
  (x62 : int64_u) (x63 : int32_u) (x64 : int16#) (x65 : int8#) (x66 : mask#)
  (x67 : unit#) =
  ()
