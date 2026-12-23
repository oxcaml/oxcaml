;; Wasm_of_ocaml runtime support
;; http://www.ocsigen.org/js_of_ocaml/
;;
;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU Lesser General Public License as published by
;; the Free Software Foundation, with linking exception;
;; either version 2.1 of the License, or (at your option) any later version.
;;
;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU Lesser General Public License for more details.
;;
;; You should have received a copy of the GNU Lesser General Public License
;; along with this program; if not, write to the Free Software
;; Foundation, Inc., 59 Temple Place - Suite 330, Boston, MA 02111-1307, USA.

;; Runtime support for code produced by the OxCaml JSIR backend, which
;; translates Flambda 2 terms to the js_of_ocaml IR instead of going through
;; bytecode. See also runtime/js/ocamlj.js.

(module
   (import "fail" "caml_failwith" (func $caml_failwith (param (ref eq))))
   (import "obj" "null" (global $null (ref eq)))
   (import "obj" "caml_is_mixed_block"
      (func $caml_is_mixed_block (param (ref eq)) (result i32)))
   (import "obj" "caml_block_index_get"
      (func $caml_block_index_get
         (param (ref eq)) (param (ref eq)) (param (ref eq)) (result (ref eq))))
   (import "obj" "caml_block_index_set"
      (func $caml_block_index_set
         (param (ref eq)) (param (ref eq)) (param (ref eq)) (param (ref eq))
         (result (ref eq))))
   (import "string" "caml_bytes_geti8"
      (func $caml_bytes_geti8 (param (ref eq)) (param i32) (result i32)))
   (import "string" "caml_bytes_set8"
      (func $caml_bytes_set8
         (param (ref eq)) (param i32) (param i32) (result (ref eq))))
   (import "bigarray" "caml_ba_uint8_geti8"
      (func $caml_ba_uint8_geti8 (param (ref eq)) (param i32) (result i32)))
   (import "bigarray" "caml_ba_uint8_set8"
      (func $caml_ba_uint8_set8
         (param (ref eq)) (param i32) (param i32) (result (ref eq))))
   (@if $portable-int
   (@then
      (import "portableint" "portable_int_val_32"
         (func $portable_int_val_32 (param (ref eq)) (result i32)))))
   (import "string" "caml_string_concat"
      (func $caml_string_concat
         (param (ref eq)) (param (ref eq)) (result (ref eq))))

   ;; [@string] expands to [array.new_fixed $bytes ...]
   (type $bytes (array (mut i8)))
   (type $block (array (mut (ref eq))))
   (type $float (struct (field f64)))

   (@string $invalid_switch_arm
      "caml_invalid_switch_arm: encountered invalid switch arm, this is a bug in Flambda2 or the Flambda2 -> JSIR pass")

   (func (export "caml_invalid_switch_arm") (result (ref eq))
      (call $caml_failwith (global.get $invalid_switch_arm))
      (ref.i31 (i32.const 0)))

   (@string $invalid_primitive
      "caml_invalid_primitive: encountered an invalid primitive, this is a bug in Flambda2 or the Flambda2 -> JSIR pass")

   (func (export "caml_invalid_primitive") (result (ref eq))
      (call $caml_failwith (global.get $invalid_primitive))
      (ref.i31 (i32.const 0)))

   (@string $invalid_expr
      "caml_invalid_expr: reached an Invalid Flambda2 expression: ")

   ;; [msg] is an OCaml string.
   (func (export "caml_invalid_expr") (param $msg (ref eq)) (result (ref eq))
      (call $caml_failwith
         (call $caml_string_concat
            (global.get $invalid_expr) (local.get $msg)))
      (ref.i31 (i32.const 0)))

   (@string $unimplemented_ext_ptr
      "External ptrs are unimplemented in WebAssembly")

   ;; caml_check_idx_base : value -> value
   ;; Returns the base of a block index access unchanged, unless it is [Null],
   ;; in which case the index is a raw address (an external pointer) that
   ;; cannot be dereferenced here, and [Failure] is raised.
   (func (export "caml_check_idx_base") (param $base (ref eq)) (result (ref eq))
      (if (ref.eq (local.get $base) (global.get $null))
         (then (call $caml_failwith (global.get $unimplemented_ext_ptr))))
      (local.get $base))

   (func $int_val (param $v (ref eq)) (result i32)
      (@if $portable-int
      (@then (call $portable_int_val_32 (local.get $v)))
      (@else (i31.get_s (ref.cast (ref i31) (local.get $v))))))

   ;; The base of a pointer to a byte is either a block, or a string, bytes
   ;; or one-dimensional bigarray of bytes. For the latter, the field index is
   ;; the position of the byte, and accesses are bounds checked and reads sign
   ;; extended, as for the string-like indices of [caml_get_idx_bytecode].
   ;; A block may also be a mixed block or an array of unboxed numbers, which
   ;; [caml_block_index_get] and [caml_block_index_set] deal with (their kind
   ;; 2 is the one of 8-bit integers).

   ;; caml_idx_base_get_int8 : base -> field index -> int8
   (func (export "caml_idx_base_get_int8")
      (param $base (ref eq)) (param $vi (ref eq)) (result (ref eq))
      (local $i i32)
      (local.set $i (call $int_val (local.get $vi)))
      (if (ref.test (ref $block) (local.get $base))
         (then
            (return
               (array.get $block
                  (ref.cast (ref $block) (local.get $base))
                  (i32.add (local.get $i) (i32.const 1))))))
      (if (ref.eq (local.get $base) (global.get $null))
         (then (call $caml_failwith (global.get $unimplemented_ext_ptr))))
      ;; Strings and bytes have the same representation.
      (if (ref.test (ref $bytes) (local.get $base))
         (then
            (return
               (ref.i31
                  (call $caml_bytes_geti8 (local.get $base) (local.get $i))))))
      (if (call $caml_is_mixed_block (local.get $base))
         (then
            (return_call $caml_block_index_get
               (local.get $base) (local.get $vi) (ref.i31 (i32.const 2)))))
      (ref.i31 (call $caml_ba_uint8_geti8 (local.get $base) (local.get $i))))

   ;; caml_idx_base_set_int8 : base -> field index -> int8 -> unit
   (func (export "caml_idx_base_set_int8")
      (param $base (ref eq)) (param $vi (ref eq)) (param $v (ref eq))
      (result (ref eq))
      (local $i i32)
      (local.set $i (call $int_val (local.get $vi)))
      (if (ref.test (ref $block) (local.get $base))
         (then
            (array.set $block
               (ref.cast (ref $block) (local.get $base))
               (i32.add (local.get $i) (i32.const 1))
               (local.get $v))
            (return (ref.i31 (i32.const 0)))))
      (if (ref.eq (local.get $base) (global.get $null))
         (then (call $caml_failwith (global.get $unimplemented_ext_ptr))))
      (if (ref.test (ref $bytes) (local.get $base))
         (then
            (return
               (call $caml_bytes_set8
                  (local.get $base) (local.get $i)
                  (call $int_val (local.get $v))))))
      (if (call $caml_is_mixed_block (local.get $base))
         (then
            (return_call $caml_block_index_set
               (local.get $base) (local.get $vi) (local.get $v)
               (ref.i31 (i32.const 2)))))
      (call $caml_ba_uint8_set8
         (local.get $base) (local.get $i) (call $int_val (local.get $v))))

   ;; caml_is_boxed_float : value -> bool
   (func (export "caml_is_boxed_float") (param $v (ref eq)) (result (ref eq))
      (ref.i31 (ref.test (ref $float) (local.get $v))))
)
