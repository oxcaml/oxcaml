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

(module
   (@if $portable-int
   (@then
      (import "portableint" "int_val_32_exn"
         (func $int_val_32_exn (param (ref eq)) (param (ref eq)) (result i32)))
      (import "portableint" "portable_int_val"
         (func $portable_int_val (param (ref eq)) (result i64)))
      (import "portableint" "portable_int_val_32"
         (func $portable_int_val_32 (param (ref eq)) (result i32)))
      (import "portableint" "checked_portable_int_val_32"
         (func $size_val (param (ref eq)) (result i32)))
   ))
   (@if $portable-int
   (@then
      (import "portableint" "val_portable_int"
         (func $val_portable_int (param i64) (result (ref eq))))
      (import "nativeint" "Nativeint_val"
         (func $Nativeint_val (param (ref eq)) (result i64))))
   (@else
      (import "nativeint" "Nativeint_val"
         (func $Nativeint_val (param (ref eq)) (result i32)))))
   (import "int32" "Int32_val"
      (func $Int32_val (param (ref eq)) (result i32)))
   (import "int64" "Int64_val"
      (func $Int64_val (param (ref eq)) (result i64)))
   (import "float32" "box_float32"
      (func $box_float32 (param f32) (result (ref eq))))
   (import "float32" "unbox_float32"
      (func $unbox_float32 (param (ref eq)) (result f32)))
   (import "fail" "caml_invalid_argument"
      (func $caml_invalid_argument (param (ref eq))))
   (import "int32" "caml_copy_int32"
      (func $caml_copy_int32 (param i32) (result (ref eq))))
   (import "int64" "caml_copy_int64"
      (func $caml_copy_int64 (param i64) (result (ref eq))))
   (@if $portable-int
   (@then
      (import "nativeint" "caml_copy_nativeint"
         (func $caml_copy_nativeint (param i64) (result (ref eq)))))
   (@else
      (import "nativeint" "caml_copy_nativeint"
         (func $caml_copy_nativeint (param i32) (result (ref eq))))))

   (type $block (array (mut (ref eq))))
   (type $bytes (array (mut i8)))
   (type $float (struct (field $f f64)))
   (type $float_array (array (mut f64)))

   (@string $Array_blit "Array.blit")
   (@string $Array_sub "Array.sub")
   (@string $Array_fill "Array.fill")

   (@string $Array_make "Array.make")

   (global $empty_array (ref eq)
      (array.new_fixed $block 1 (ref.i31 (i32.const 0))))

   (@if $portable-int
   (@then
      (func $nonneg_int_val_exn
         (param $v (ref eq)) (param $msg (ref eq)) (result i32)
         (local $i i64)
         (local.set $i (call $portable_int_val (local.get $v)))
         (if (i64.ge_u (local.get $i) (i64.const 0x80000000))
            (then (call $caml_invalid_argument (local.get $msg))))
         (i32.wrap_i64 (local.get $i)))
   ))

   (func $caml_make_vect
      (export "caml_make_vect") (export "caml_array_make")
      (param $n (ref eq)) (param $v (ref eq)) (result (ref eq))
      (local $sz i32) (local $b (ref $block)) (local $f f64)
      (local $fv (ref $float))
      (@if $portable-int
      (@then (local.set $sz (call $size_val (local.get $n))))
      (@else
      (local.set $sz (i31.get_s (ref.cast (ref i31) (local.get $n))))
      ))
      (if (i32.ge_u (local.get $sz) (i32.const 0xfffffff))
         (then (call $caml_invalid_argument (global.get $Array_make))))
      (if (i32.eqz (local.get $sz)) (then (return (global.get $empty_array))))
      (drop (block $not_float (result (ref eq))
         (local.set $fv
            (br_on_cast_fail $not_float (ref eq) (ref $float)
               (local.get $v)))
         (local.set $f (struct.get $float 0 (local.get $fv)))
         ;; A float init builds an unboxed float array, which has the tighter
         ;; size limit of the dedicated floatarray primitives, not the generic
         ;; one checked above.
         (if (i32.ge_u (local.get $sz) (i32.const 0x7ffffff))
            (then (call $caml_invalid_argument (global.get $Array_make))))
         (return (array.new $float_array (local.get $f) (local.get $sz)))))
      (local.set $b
         (array.new $block (local.get $v)
            (i32.add (local.get $sz) (i32.const 1))))
      (array.set $block (local.get $b) (i32.const 0) (ref.i31 (i32.const 0)))
      (local.get $b))

   ;; Unlike [caml_make_vect], a uniform array is always an ordinary block
   ;; with boxed float elements, mirroring [caml_uniform_array_make] in the
   ;; OCaml runtime's array.c, which never uses the flat float representation.
   (func (export "caml_uniform_array_make")
         (export "caml_uniform_array_make_local")
      (param $n (ref eq)) (param $v (ref eq)) (result (ref eq))
      (local $sz i32) (local $b (ref $block))
      (@if $portable-int
      (@then (local.set $sz (call $size_val (local.get $n))))
      (@else
      (local.set $sz (i31.get_s (ref.cast (ref i31) (local.get $n))))
      ))
      (if (i32.ge_u (local.get $sz) (i32.const 0xfffffff))
         (then (call $caml_invalid_argument (global.get $Array_make))))
      (if (i32.eqz (local.get $sz)) (then (return (global.get $empty_array))))
      (local.set $b
         (array.new $block (local.get $v)
            (i32.add (local.get $sz) (i32.const 1))))
      (array.set $block (local.get $b) (i32.const 0) (ref.i31 (i32.const 0)))
      (local.get $b))

   (func (export "caml_floatarray_make") (export "caml_floatarray_make_local")
         (export "caml_floatarray_make_unboxed_local")
      (param $n (ref eq)) (param $v (ref eq)) (result (ref eq))
      (local $sz i32) (local $f f64)
      (@if $portable-int
      (@then (local.set $sz (call $size_val (local.get $n))))
      (@else
      (local.set $sz (i31.get_s (ref.cast (ref i31) (local.get $n))))
      ))
      (if (i32.ge_u (local.get $sz) (i32.const 0x7ffffff))
         (then (call $caml_invalid_argument (global.get $Array_make))))
      (if (i32.eqz (local.get $sz)) (then (return (global.get $empty_array))))
      (local.set $f
         (struct.get $float 0
            (ref.cast (ref $float) (local.get $v))))
      (array.new $float_array (local.get $f) (local.get $sz)))

   (func $caml_floatarray_create
      (export "caml_make_float_vect") (export "caml_floatarray_create")
      (export "caml_array_create_float") (export "caml_floatarray_create_local")
      (export "caml_make_unboxed_float64_vect_bytecode")
      (param $n (ref eq)) (result (ref eq))
      (local $sz i32)
      (@if $portable-int
      (@then (local.set $sz (call $size_val (local.get $n))))
      (@else
      (local.set $sz (i31.get_s (ref.cast (ref i31) (local.get $n))))
      ))
      (if (i32.ge_u (local.get $sz) (i32.const 0x7ffffff))
         (then (call $caml_invalid_argument (global.get $Array_make))))
      (if (i32.eqz (local.get $sz)) (then (return (global.get $empty_array))))
      (array.new $float_array (f64.const 0) (local.get $sz)))

   (func (export "caml_make_untagged_int_vect_bytecode")
      (export "caml_make_untagged_int8_vect_bytecode")
      (export "caml_make_untagged_int16_vect_bytecode")
      (param $n (ref eq)) (result (ref eq))
      (return_call $caml_make_vect (local.get $n) (ref.i31 (i32.const 0))))

   (func (export "caml_make_unboxed_int32_vect_bytecode")
      (param $n (ref eq)) (result (ref eq))
      (return_call $caml_make_vect (local.get $n)
         (call $caml_copy_int32 (i32.const 0))))

   (func (export "caml_make_unboxed_int64_vect_bytecode")
      (param $n (ref eq)) (result (ref eq))
      (return_call $caml_make_vect (local.get $n)
         (call $caml_copy_int64 (i64.const 0))))

   (func (export "caml_make_unboxed_nativeint_vect_bytecode")
      (param $n (ref eq)) (result (ref eq))
      (return_call $caml_make_vect (local.get $n)
         (@if $portable-int
         (@then (call $caml_copy_nativeint (i64.const 0)))
         (@else (call $caml_copy_nativeint (i32.const 0))))))

   ;; Arrays of unboxed numbers of the OxCaml JSIR backend, whose elements
   ;; are stored unboxed (see [Type.unboxed_array_type] in the compiler). The
   ;; arrays of bytecode programs are blocks of boxed numbers instead. The
   ;; elements are 64-bit integers for [int64#] (and for [nativeint#] and
   ;; [int#] with 63-bit integers), 32-bit integers for [int32#] (and for
   ;; [nativeint#] and [int#] otherwise), and so on. These types are not
   ;; final, which keeps the arrays of 8-bit integers apart from strings.
   (type $unboxed_i64_array (sub (array (mut i64))))
   (type $unboxed_i32_array (sub (array (mut i32))))
   (type $unboxed_f32_array (sub (array (mut f32))))
   (type $unboxed_i16_array (sub (array (mut i16))))
   (type $unboxed_i8_array (sub (array (mut i8))))

   (func $unboxed_array_size (param $n (ref eq)) (result i32)
      (local $sz i32)
      (@if $portable-int
      (@then (local.set $sz (call $size_val (local.get $n))))
      (@else
      (local.set $sz (i31.get_s (ref.cast (ref i31) (local.get $n))))
      ))
      (if (i32.ge_u (local.get $sz) (i32.const 0x7ffffff))
         (then (call $caml_invalid_argument (global.get $Array_make))))
      (local.get $sz))

   (func $make_unboxed_i64_array (export "caml_make_unboxed_int64_array")
      (param $n (ref eq)) (result (ref eq))
      (array.new $unboxed_i64_array (i64.const 0)
         (call $unboxed_array_size (local.get $n))))

   (func $make_unboxed_i32_array (export "caml_make_unboxed_int32_array")
      (param $n (ref eq)) (result (ref eq))
      (array.new $unboxed_i32_array (i32.const 0)
         (call $unboxed_array_size (local.get $n))))

   (func (export "caml_make_unboxed_nativeint_array")
      (export "caml_make_untagged_int_array")
      (param $n (ref eq)) (result (ref eq))
      (@if $portable-int
      (@then (return_call $make_unboxed_i64_array (local.get $n)))
      (@else (return_call $make_unboxed_i32_array (local.get $n)))))

   (func (export "caml_make_unboxed_float32_array")
      (param $n (ref eq)) (result (ref eq))
      (array.new $unboxed_f32_array (f32.const 0)
         (call $unboxed_array_size (local.get $n))))

   (func (export "caml_make_untagged_int16_array")
      (param $n (ref eq)) (result (ref eq))
      (array.new $unboxed_i16_array (i32.const 0)
         (call $unboxed_array_size (local.get $n))))

   (func (export "caml_make_untagged_int8_array")
      (param $n (ref eq)) (result (ref eq))
      (array.new $unboxed_i8_array (i32.const 0)
         (call $unboxed_array_size (local.get $n))))

   ;; The length of an array of unboxed numbers, and -1 for any other value.
   (func $caml_unboxed_array_length (export "caml_unboxed_array_length")
      (param $v (ref eq)) (result i32)
      (drop (block $not_i64 (result (ref eq))
         (return
            (array.len
               (br_on_cast_fail $not_i64 (ref eq) (ref $unboxed_i64_array)
                  (local.get $v))))))
      (drop (block $not_i32 (result (ref eq))
         (return
            (array.len
               (br_on_cast_fail $not_i32 (ref eq) (ref $unboxed_i32_array)
                  (local.get $v))))))
      (drop (block $not_f32 (result (ref eq))
         (return
            (array.len
               (br_on_cast_fail $not_f32 (ref eq) (ref $unboxed_f32_array)
                  (local.get $v))))))
      (drop (block $not_i16 (result (ref eq))
         (return
            (array.len
               (br_on_cast_fail $not_i16 (ref eq) (ref $unboxed_i16_array)
                  (local.get $v))))))
      (drop (block $not_i8 (result (ref eq))
         (return
            (array.len
               (br_on_cast_fail $not_i8 (ref eq) (ref $unboxed_i8_array)
                  (local.get $v))))))
      (i32.const -1))

   ;; The tag that the array has in native code, where it depends on the
   ;; length of the array. The arrays of [nativeint#] and [int#] cannot be
   ;; told apart from the ones of [int64#] and [int32#], and have their tags.
   (func (export "caml_unboxed_array_tag") (param $v (ref eq)) (result i32)
      (local $r i32)
      (drop (block $not_i64 (result (ref eq))
         (drop
            (br_on_cast_fail $not_i64 (ref eq) (ref $unboxed_i64_array)
               (local.get $v)))
         (return (i32.const 1))))
      (drop (block $not_i32 (result (ref eq))
         (return
            (i32.add (i32.const 2)
               (i32.and (i32.const 1)
                  (array.len
                     (br_on_cast_fail $not_i32 (ref eq)
                        (ref $unboxed_i32_array) (local.get $v))))))))
      (drop (block $not_f32 (result (ref eq))
         (return
            (i32.add (i32.const 4)
               (i32.and (i32.const 1)
                  (array.len
                     (br_on_cast_fail $not_f32 (ref eq)
                        (ref $unboxed_f32_array) (local.get $v))))))))
      (drop (block $not_i16 (result (ref eq))
         (local.set $r
            (i32.and (i32.const 3)
               (array.len
                  (br_on_cast_fail $not_i16 (ref eq) (ref $unboxed_i16_array)
                     (local.get $v)))))
         (return
            (if (result i32) (local.get $r)
               (then (i32.sub (i32.const 16) (local.get $r)))
               (else (i32.const 12))))))
      (drop (block $not_i8 (result (ref eq))
         (local.set $r
            (i32.and (i32.const 7)
               (array.len
                  (br_on_cast_fail $not_i8 (ref eq) (ref $unboxed_i8_array)
                     (local.get $v)))))
         (return
            (if (result i32) (local.get $r)
               (then (i32.sub (i32.const 24) (local.get $r)))
               (else (i32.const 16))))))
      (i32.const -1))

   ;; A copy of an array of unboxed numbers.
   (func (export "caml_unboxed_array_dup") (param $v (ref eq)) (result (ref eq))
      (local $a64 (ref $unboxed_i64_array))
      (local $b64 (ref $unboxed_i64_array))
      (local $a32 (ref $unboxed_i32_array))
      (local $b32 (ref $unboxed_i32_array))
      (local $af32 (ref $unboxed_f32_array))
      (local $bf32 (ref $unboxed_f32_array))
      (local $a16 (ref $unboxed_i16_array))
      (local $b16 (ref $unboxed_i16_array))
      (local $a8 (ref $unboxed_i8_array)) (local $b8 (ref $unboxed_i8_array))
      (local $len i32)
      (drop (block $not_i64 (result (ref eq))
         (local.set $a64
            (br_on_cast_fail $not_i64 (ref eq) (ref $unboxed_i64_array)
               (local.get $v)))
         (local.set $len (array.len (local.get $a64)))
         (local.set $b64
            (array.new $unboxed_i64_array (i64.const 0) (local.get $len)))
         (array.copy $unboxed_i64_array $unboxed_i64_array
            (local.get $b64) (i32.const 0) (local.get $a64) (i32.const 0)
            (local.get $len))
         (return (local.get $b64))))
      (drop (block $not_i32 (result (ref eq))
         (local.set $a32
            (br_on_cast_fail $not_i32 (ref eq) (ref $unboxed_i32_array)
               (local.get $v)))
         (local.set $len (array.len (local.get $a32)))
         (local.set $b32
            (array.new $unboxed_i32_array (i32.const 0) (local.get $len)))
         (array.copy $unboxed_i32_array $unboxed_i32_array
            (local.get $b32) (i32.const 0) (local.get $a32) (i32.const 0)
            (local.get $len))
         (return (local.get $b32))))
      (drop (block $not_f32 (result (ref eq))
         (local.set $af32
            (br_on_cast_fail $not_f32 (ref eq) (ref $unboxed_f32_array)
               (local.get $v)))
         (local.set $len (array.len (local.get $af32)))
         (local.set $bf32
            (array.new $unboxed_f32_array (f32.const 0) (local.get $len)))
         (array.copy $unboxed_f32_array $unboxed_f32_array
            (local.get $bf32) (i32.const 0) (local.get $af32) (i32.const 0)
            (local.get $len))
         (return (local.get $bf32))))
      (drop (block $not_i16 (result (ref eq))
         (local.set $a16
            (br_on_cast_fail $not_i16 (ref eq) (ref $unboxed_i16_array)
               (local.get $v)))
         (local.set $len (array.len (local.get $a16)))
         (local.set $b16
            (array.new $unboxed_i16_array (i32.const 0) (local.get $len)))
         (array.copy $unboxed_i16_array $unboxed_i16_array
            (local.get $b16) (i32.const 0) (local.get $a16) (i32.const 0)
            (local.get $len))
         (return (local.get $b16))))
      (local.set $a8 (ref.cast (ref $unboxed_i8_array) (local.get $v)))
      (local.set $len (array.len (local.get $a8)))
      (local.set $b8
         (array.new $unboxed_i8_array (i32.const 0) (local.get $len)))
      (array.copy $unboxed_i8_array $unboxed_i8_array
         (local.get $b8) (i32.const 0) (local.get $a8) (i32.const 0)
         (local.get $len))
      (local.get $b8))

   ;; The Wasm array type determines how to box or unbox an element, except
   ;; that [int#] (kind 1) and [nativeint#] (kind 6) share the array type of
   ;; [int32#] or [int64#]. See [To_jsir_target.block_index_kind].
   (func (export "caml_unboxed_array_get")
      (param $v (ref eq)) (param $i i32) (param $kind i32) (result (ref eq))
      (local $l i64) (local $n i32)
      (drop (block $not_i64 (result (ref eq))
         (local.set $l
            (array.get $unboxed_i64_array
               (br_on_cast_fail $not_i64 (ref eq) (ref $unboxed_i64_array)
                  (local.get $v))
               (local.get $i)))
         (@if $portable-int
         (@then
            (if (i32.eq (local.get $kind) (i32.const 1))
               (then (return_call $val_portable_int (local.get $l))))
            (if (i32.eq (local.get $kind) (i32.const 6))
               (then (return_call $caml_copy_nativeint (local.get $l))))))
         (return_call $caml_copy_int64 (local.get $l))))
      (drop (block $not_i32 (result (ref eq))
         (local.set $n
            (array.get $unboxed_i32_array
               (br_on_cast_fail $not_i32 (ref eq) (ref $unboxed_i32_array)
                  (local.get $v))
               (local.get $i)))
         (@if (not $portable-int)
         (@then
            (if (i32.eq (local.get $kind) (i32.const 1))
               (then (return (ref.i31 (local.get $n)))))
            (if (i32.eq (local.get $kind) (i32.const 6))
               (then (return_call $caml_copy_nativeint (local.get $n))))))
         (return_call $caml_copy_int32 (local.get $n))))
      (drop (block $not_f32 (result (ref eq))
         (return_call $box_float32
            (array.get $unboxed_f32_array
               (br_on_cast_fail $not_f32 (ref eq) (ref $unboxed_f32_array)
                  (local.get $v))
               (local.get $i)))))
      (drop (block $not_i16 (result (ref eq))
         (return
            (ref.i31
               (array.get_s $unboxed_i16_array
                  (br_on_cast_fail $not_i16 (ref eq) (ref $unboxed_i16_array)
                     (local.get $v))
                  (local.get $i))))))
      (ref.i31
         (array.get_s $unboxed_i8_array
            (ref.cast (ref $unboxed_i8_array) (local.get $v))
            (local.get $i))))

   (func $small_int_val (param $x (ref eq)) (result i32)
      (@if $portable-int
      (@then (call $portable_int_val_32 (local.get $x)))
      (@else (i31.get_s (ref.cast (ref i31) (local.get $x))))))

   (func (export "caml_unboxed_array_set")
      (param $v (ref eq)) (param $i i32) (param $kind i32) (param $x (ref eq))
      (local $a64 (ref $unboxed_i64_array))
      (local $a32 (ref $unboxed_i32_array))
      (drop (block $not_i64 (result (ref eq))
         (local.set $a64
            (br_on_cast_fail $not_i64 (ref eq) (ref $unboxed_i64_array)
               (local.get $v)))
         (@if $portable-int
         (@then
            (if (i32.eq (local.get $kind) (i32.const 1))
               (then
                  (array.set $unboxed_i64_array (local.get $a64) (local.get $i)
                     (call $portable_int_val (local.get $x)))
                  (return)))
            (if (i32.eq (local.get $kind) (i32.const 6))
               (then
                  (array.set $unboxed_i64_array (local.get $a64) (local.get $i)
                     (call $Nativeint_val (local.get $x)))
                  (return)))))
         (array.set $unboxed_i64_array (local.get $a64) (local.get $i)
            (call $Int64_val (local.get $x)))
         (return)))
      (drop (block $not_i32 (result (ref eq))
         (local.set $a32
            (br_on_cast_fail $not_i32 (ref eq) (ref $unboxed_i32_array)
               (local.get $v)))
         (@if (not $portable-int)
         (@then
            (if (i32.eq (local.get $kind) (i32.const 1))
               (then
                  (array.set $unboxed_i32_array (local.get $a32) (local.get $i)
                     (call $small_int_val (local.get $x)))
                  (return)))
            (if (i32.eq (local.get $kind) (i32.const 6))
               (then
                  (array.set $unboxed_i32_array (local.get $a32) (local.get $i)
                     (call $Nativeint_val (local.get $x)))
                  (return)))))
         (array.set $unboxed_i32_array (local.get $a32) (local.get $i)
            (call $Int32_val (local.get $x)))
         (return)))
      (drop (block $not_f32 (result (ref eq))
         (array.set $unboxed_f32_array
            (br_on_cast_fail $not_f32 (ref eq) (ref $unboxed_f32_array)
               (local.get $v))
            (local.get $i) (call $unbox_float32 (local.get $x)))
         (return)))
      (drop (block $not_i16 (result (ref eq))
         (array.set $unboxed_i16_array
            (br_on_cast_fail $not_i16 (ref eq) (ref $unboxed_i16_array)
               (local.get $v))
            (local.get $i) (call $small_int_val (local.get $x)))
         (return)))
      (array.set $unboxed_i8_array
         (ref.cast (ref $unboxed_i8_array) (local.get $v))
         (local.get $i) (call $small_int_val (local.get $x))))

   (@string $makearray_dynamic_nothing
      "%makearray_dynamic: the only array that can be initialized with nothing is a zero-length array")
   (@string $makearray_dynamic_too_large
      "%makearray_dynamic: array size too large")

   ;; The number of fields of an array of [len] unboxed products of [n]
   ;; components each.
   (func $makearray_dynamic_size
      (param $vn (ref eq)) (param $vlen (ref eq)) (result i32)
      (local $n i64) (local $len i64)
      (@if $portable-int
      (@then
         (local.set $n (call $portable_int_val (local.get $vn)))
         (local.set $len (call $portable_int_val (local.get $vlen))))
      (@else
         (local.set $n
            (i64.extend_i32_s
               (i31.get_s (ref.cast (ref i31) (local.get $vn)))))
         (local.set $len
            (i64.extend_i32_s
               (i31.get_s (ref.cast (ref i31) (local.get $vlen)))))))
      (if (i32.or (i64.eqz (local.get $n)) (i64.eqz (local.get $len)))
         (then (return (i32.const 0))))
      (if (i64.lt_s (local.get $n) (i64.const 1))
         (then
            (call $caml_invalid_argument
               (global.get $makearray_dynamic_nothing))))
      (if (i32.or (i64.ge_u (local.get $len) (i64.const 0xfffffff))
             (i32.or (i64.ge_u (local.get $n) (i64.const 0xfffffff))
                (i64.ge_u (i64.mul (local.get $n) (local.get $len))
                   (i64.const 0xfffffff))))
         (then
            (call $caml_invalid_argument
               (global.get $makearray_dynamic_too_large))))
      (i32.wrap_i64 (i64.mul (local.get $n) (local.get $len))))

   (func (export "caml_makearray_dynamic_non_scannable_unboxed_product")
      (param $n (ref eq)) (param $is_local (ref eq)) (param $len (ref eq))
      (result (ref eq))
      (local $sz i32) (local $b (ref $block))
      (local.set $sz
         (call $makearray_dynamic_size (local.get $n) (local.get $len)))
      (if (i32.eqz (local.get $sz)) (then (return (global.get $empty_array))))
      (local.set $b
         (array.new $block (ref.i31 (i32.const 0))
            (i32.add (local.get $sz) (i32.const 1))))
      (local.get $b))

   ;; [init] is a block holding the unarized components of one element.
   (func (export "caml_makearray_dynamic_scannable_unboxed_product")
      (param $vinit (ref eq)) (param $is_local (ref eq)) (param $len (ref eq))
      (result (ref eq))
      (local $init (ref $block)) (local $b (ref $block))
      (local $n i32) (local $sz i32) (local $i i32)
      (local.set $init (ref.cast (ref $block) (local.get $vinit)))
      (local.set $n
         (i32.sub (array.len (local.get $init)) (i32.const 1)))
      (local.set $sz
         (call $makearray_dynamic_size
            (ref.i31 (local.get $n)) (local.get $len)))
      (if (i32.eqz (local.get $sz)) (then (return (global.get $empty_array))))
      (local.set $b
         (array.new $block (ref.i31 (i32.const 0))
            (i32.add (local.get $sz) (i32.const 1))))
      (loop $loop
         (array.set $block (local.get $b)
            (i32.add (local.get $i) (i32.const 1))
            (array.get $block (local.get $init)
               (i32.add (i32.rem_u (local.get $i) (local.get $n))
                  (i32.const 1))))
         (local.set $i (i32.add (local.get $i) (i32.const 1)))
         (br_if $loop (i32.lt_u (local.get $i) (local.get $sz))))
      (local.get $b))

   (func (export "caml_array_of_uniform_array") (export "caml_make_array")
      (param $vinit (ref eq)) (result (ref eq))
      (local $init (ref $block)) (local $res (ref $float_array))
      (local $size i32) (local $i i32)
      (local.set $init (ref.cast (ref $block) (local.get $vinit)))
      (local.set $size (array.len (local.get $init)))
      (if (i32.ne (local.get $size) (i32.const 1))
         (then
            (if (ref.test (ref $float)
                   (array.get $block (local.get $init) (i32.const 1)))
               (then
                  (local.set $size (i32.sub (local.get $size) (i32.const 1)))
                  (local.set $res
                     (array.new $float_array (f64.const 0) (local.get $size)))
                  (loop $loop
                     (array.set $float_array (local.get $res) (local.get $i)
                        (struct.get $float 0
                           (ref.cast (ref $float)
                              (array.get $block (local.get $init)
                                 (i32.add (local.get $i) (i32.const 1))))))
                     (local.set $i (i32.add (local.get $i) (i32.const 1)))
                     (br_if $loop (i32.lt_u (local.get $i) (local.get $size))))
                  (return (local.get $res))))))
      (return (local.get $init)))

   (func (export "caml_floatarray_unsafe_get")
      (param $a (ref eq)) (param $i (ref eq)) (result (ref eq))
      (struct.new $float
         (@if $portable-int
         (@then
            ;; Unsafe accessors truncate, as they do natively.
            (array.get $float_array (ref.cast (ref $float_array) (local.get $a))
               (call $portable_int_val_32 (local.get $i))))
         (@else
         (array.get $float_array (ref.cast (ref $float_array) (local.get $a))
            (i31.get_s (ref.cast (ref i31) (local.get $i))))))
         ))

   (func (export "caml_floatarray_unsafe_set")
      (param $a (ref eq)) (param $i (ref eq)) (param $v (ref eq))
      (result (ref eq))
      (@if $portable-int
      (@then
         ;; Unsafe accessors truncate, as they do natively.
         (array.set $float_array (ref.cast (ref $float_array) (local.get $a))
            (call $portable_int_val_32 (local.get $i))
            (struct.get $float 0 (ref.cast (ref $float) (local.get $v)))))
      (@else
      (array.set $float_array (ref.cast (ref $float_array) (local.get $a))
         (i31.get_s (ref.cast (ref i31) (local.get $i)))
         (struct.get $float 0 (ref.cast (ref $float) (local.get $v))))
      ))
      (ref.i31 (i32.const 0)))

   (func (export "caml_array_sub") (export "caml_array_sub_local")
      (export "caml_uniform_array_sub")
      (export "caml_uniform_array_sub_local")
      (param $a (ref eq)) (param $i (ref eq)) (param $vlen (ref eq))
      (result (ref eq))
      (local $a1 (ref $block)) (local $a2 (ref $block)) (local $len i32)
      (local $fa1 (ref $float_array)) (local $fa2 (ref $float_array))
      (@if $portable-int
      (@then
         (local.set $len (call $nonneg_int_val_exn (local.get $vlen)
                            (global.get $Array_sub))))
      (@else
      (local.set $len (i31.get_u (ref.cast (ref i31) (local.get $vlen))))
      ))
      (if (i32.eqz (local.get $len)) (then (return (global.get $empty_array))))
      (drop (block $not_block (result (ref eq))
         (local.set $a1
            (br_on_cast_fail $not_block (ref eq) (ref $block) (local.get $a)))
         (local.set $a2 (array.new $block (ref.i31 (i32.const 0))
                           (i32.add (local.get $len) (i32.const 1))))
         (array.set $block (local.get $a2) (i32.const 0)
            (array.get $block (local.get $a1) (i32.const 0)))
         (@if $portable-int
         (@then
            (array.copy $block $block
               (local.get $a2) (i32.const 1) (local.get $a1)
               (i32.add (call $nonneg_int_val_exn (local.get $i)
                           (global.get $Array_sub))
                  (i32.const 1))
               (local.get $len)))
         (@else
         (array.copy $block $block
            (local.get $a2) (i32.const 1) (local.get $a1)
            (i32.add (i31.get_u (ref.cast (ref i31) (local.get $i)))
               (i32.const 1))
            (local.get $len))
         ))
         (return (local.get $a2))))
      (local.set $fa1 (ref.cast (ref $float_array) (local.get $a)))
      (local.set $fa2 (array.new $float_array (f64.const 0) (local.get $len)))
      (@if $portable-int
      (@then
         (array.copy $float_array $float_array
            (local.get $fa2) (i32.const 0) (local.get $fa1)
            (call $nonneg_int_val_exn (local.get $i) (global.get $Array_sub))
            (local.get $len)))
      (@else
      (array.copy $float_array $float_array
         (local.get $fa2) (i32.const 0) (local.get $fa1)
         (i31.get_u (ref.cast (ref i31) (local.get $i)))
         (local.get $len))
      ))
      (local.get $fa2))

   (func (export "caml_floatarray_sub") (export "caml_floatarray_sub_local")
      (param $a (ref eq)) (param $i (ref eq)) (param $vlen (ref eq))
      (result (ref eq))
      (local $len i32)
      (local $fa1 (ref $float_array)) (local $fa2 (ref $float_array))
      (@if $portable-int
      (@then
         (local.set $len (call $nonneg_int_val_exn (local.get $vlen)
                            (global.get $Array_sub))))
      (@else
      (local.set $len (i31.get_u (ref.cast (ref i31) (local.get $vlen))))
      ))
      (if (i32.eqz (local.get $len)) (then (return (global.get $empty_array))))
      (local.set $fa1 (ref.cast (ref $float_array) (local.get $a)))
      (local.set $fa2 (array.new $float_array (f64.const 0) (local.get $len)))
      (@if $portable-int
      (@then
         (array.copy $float_array $float_array
            (local.get $fa2) (i32.const 0) (local.get $fa1)
            (call $nonneg_int_val_exn (local.get $i) (global.get $Array_sub))
            (local.get $len)))
      (@else
      (array.copy $float_array $float_array
         (local.get $fa2) (i32.const 0) (local.get $fa1)
         (i31.get_u (ref.cast (ref i31) (local.get $i)))
         (local.get $len))
      ))
      (local.get $fa2))

   (func $caml_floatarray_dup (param $a (ref $float_array)) (result (ref eq))
      (local $a' (ref $float_array))
      (local $len i32)
      (local.set $len (array.len (local.get $a)))
      (local.set $a' (array.new $float_array (f64.const 0) (local.get $len)))
      (array.copy $float_array $float_array
         (local.get $a') (i32.const 0) (local.get $a) (i32.const 0)
         (local.get $len))
      (local.get $a'))

   (func (export "caml_array_append") (export "caml_array_append_local")
         (export "caml_uniform_array_append")
         (export "caml_uniform_array_append_local")
      (param $va1 (ref eq)) (param $va2 (ref eq)) (result (ref eq))
      (local $a1 (ref $block)) (local $a2 (ref $block)) (local $a (ref $block))
      (local $fa1 (ref $float_array)) (local $fa2 (ref $float_array))
      (local $fa (ref $float_array))
      (local $l1 i32) (local $l2 i32)
      (drop (block $a1_not_block (result (ref eq))
         (local.set $a1
            (br_on_cast_fail $a1_not_block (ref eq) (ref $block)
               (local.get $va1)))
         (drop (block $a2_not_block (result (ref eq))
            (local.set $a2
               (br_on_cast_fail $a2_not_block (ref eq) (ref $block)
                  (local.get $va2)))
            (local.set $l1 (array.len (local.get $a1)))
            (local.set $l2 (array.len (local.get $a2)))
            (local.set $a
               (array.new $block (ref.i31 (i32.const 0))
                  (i32.sub (i32.add (local.get $l1) (local.get $l2))
                     (i32.const 1))))
            (array.copy $block $block
               (local.get $a) (i32.const 1) (local.get $a1) (i32.const 1)
               (i32.sub (local.get $l1) (i32.const 1)))
            (array.copy $block $block
               (local.get $a) (local.get $l1) (local.get $a2) (i32.const 1)
               (i32.sub (local.get $l2) (i32.const 1)))
            (return (local.get $a))))
         (return_call $caml_floatarray_dup
            (ref.cast (ref $float_array) (local.get $va2)))))
      (local.set $fa1 (ref.cast (ref $float_array) (local.get $va1)))
      (drop (block $a2_not_float_array (result (ref eq))
         (local.set $fa2
            (br_on_cast_fail $a2_not_float_array (ref eq) (ref $float_array)
               (local.get $va2)))
         (local.set $l1 (array.len (local.get $fa1)))
         (local.set $l2 (array.len (local.get $fa2)))
         (local.set $fa
            (array.new $float_array (f64.const 0)
               (i32.add (local.get $l1) (local.get $l2))))
         (array.copy $float_array $float_array
            (local.get $fa) (i32.const 0) (local.get $fa1) (i32.const 0)
            (local.get $l1))
         (array.copy $float_array $float_array
            (local.get $fa) (local.get $l1) (local.get $fa2) (i32.const 0)
            (local.get $l2))
         (return (local.get $fa))))
      (return_call $caml_floatarray_dup (local.get $fa1)))

   (func (export "caml_floatarray_append") (export "caml_floatarray_append_local")
      (param $va1 (ref eq)) (param $va2 (ref eq)) (result (ref eq))
      (local $fa1 (ref $float_array)) (local $fa2 (ref $float_array))
      (local $fa (ref $float_array))
      (local $l1 i32) (local $l2 i32)
      (local.set $fa1 (ref.cast (ref $float_array) (local.get $va1)))
      (drop (block $a2_not_float_array (result (ref eq))
         (local.set $fa2
            (br_on_cast_fail $a2_not_float_array (ref eq) (ref $float_array)
               (local.get $va2)))
         (local.set $l1 (array.len (local.get $fa1)))
         (local.set $l2 (array.len (local.get $fa2)))
         (local.set $fa
            (array.new $float_array (f64.const 0)
               (i32.add (local.get $l1) (local.get $l2))))
         (array.copy $float_array $float_array
            (local.get $fa) (i32.const 0) (local.get $fa1) (i32.const 0)
            (local.get $l1))
         (array.copy $float_array $float_array
            (local.get $fa) (local.get $l1) (local.get $fa2) (i32.const 0)
            (local.get $l2))
         (return (local.get $fa))))
      (return_call $caml_floatarray_dup (local.get $fa1)))

   (func (export "caml_array_concat") (export "caml_array_concat_local")
      (param $vl (ref eq)) (result (ref eq))
      (local $i i32) (local $len i32)
      (local $l (ref eq)) (local $v (ref eq))
      (local $isfloat i32)
      (local $b (ref $block))
      (local $a (ref $block)) (local $a' (ref $block))
      (local $fa (ref $float_array)) (local $fa' (ref $float_array))
      (local.set $l (local.get $vl))
      (local.set $len (i32.const 0))
      (loop $compute_length
         (drop (block $exit (result (ref eq))
             (local.set $b
                (br_on_cast_fail $exit (ref eq) (ref $block) (local.get $l)))
             (local.set $v (array.get $block (local.get $b) (i32.const 1)))
             (block $continue
                (drop (block $not_block (result (ref eq))
                   (local.set $len
                      (i32.add (local.get $len)
                         (i32.sub
                            (array.len
                               (br_on_cast_fail $not_block (ref eq) (ref $block)
                                  (local.get $v)))
                            (i32.const 1))))
                   (br $continue)))
                (local.set $len
                   (i32.add (local.get $len)
                      (array.len (ref.cast (ref $float_array) (local.get $v)))))
                (local.set $isfloat (i32.const 1)))
             (local.set $l (array.get $block (local.get $b) (i32.const 2)))
             (br $compute_length))))
      (if (result (ref eq)) (local.get $isfloat)
         (then
            (local.set $fa
               (array.new $float_array (f64.const 0) (local.get $len)))
            (local.set $l (local.get $vl))
            (local.set $i (i32.const 0))
            (loop $fill
               (drop (block $exit (result (ref eq))
                   (local.set $b
                      (br_on_cast_fail $exit (ref eq) (ref $block)
                         (local.get $l)))
                   (local.set $l (array.get $block (local.get $b) (i32.const 2)))
                   (drop (block $not_float (result (ref eq))
                      (local.set $fa'
                         (br_on_cast_fail $not_float (ref eq) (ref $float_array)
                            (array.get $block (local.get $b) (i32.const 1))))
                      (local.set $len (array.len (local.get $fa')))
                      (array.copy $float_array $float_array
                         (local.get $fa) (local.get $i)
                         (local.get $fa') (i32.const 0)
                         (local.get $len))
                      (local.set $i (i32.add (local.get $i) (local.get $len)))
                      (br $fill)))
                   (br $fill))))
            (local.get $fa))
         (else
            (local.set $a
               (array.new $block (ref.i31 (i32.const 0))
                  (i32.add (local.get $len) (i32.const 1))))
            (local.set $l (local.get $vl))
            (local.set $i (i32.const 1))
            (loop $fill
               (drop (block $exit (result (ref eq))
                   (local.set $b
                      (br_on_cast_fail $exit (ref eq) (ref $block)
                         (local.get $l)))
                   (local.set $a'
                      (ref.cast (ref $block)
                         (array.get $block (local.get $b) (i32.const 1))))
                   (local.set $len
                      (i32.sub (array.len (local.get $a')) (i32.const 1)))
                   (array.copy $block $block
                      (local.get $a) (local.get $i)
                      (local.get $a') (i32.const 1)
                      (local.get $len))
                   (local.set $i (i32.add (local.get $i) (local.get $len)))
                   (local.set $l (array.get $block (local.get $b) (i32.const 2)))
                   (br $fill))))
            (local.get $a))))

   (func (export "caml_floatarray_concat") (export "caml_floatarray_concat_local")
      (param $vl (ref eq)) (result (ref eq))
      (local $i i32) (local $len i32)
      (local $l (ref eq)) (local $v (ref eq))
      (local $b (ref $block))
      (local $fa (ref $float_array)) (local $fa' (ref $float_array))
      (local.set $l (local.get $vl))
      (local.set $len (i32.const 0))
      (loop $compute_length
         (drop (block $exit (result (ref eq))
            (local.set $b
               (br_on_cast_fail $exit (ref eq) (ref $block) (local.get $l)))
            (local.set $v (array.get $block (local.get $b) (i32.const 1)))
            (if (ref.test (ref $float_array) (local.get $v))
               (then
                  (local.set $len
                     (i32.add (local.get $len)
                        (array.len
                           (ref.cast (ref $float_array) (local.get $v)))))))
            (local.set $l (array.get $block (local.get $b) (i32.const 2)))
            (br $compute_length))))
      (local.set $fa
         (array.new $float_array (f64.const 0) (local.get $len)))
      (local.set $l (local.get $vl))
      (local.set $i (i32.const 0))
      (loop $fill
         (drop (block $exit (result (ref eq))
             (local.set $b
                (br_on_cast_fail $exit (ref eq) (ref $block)
                   (local.get $l)))
             (local.set $l (array.get $block (local.get $b) (i32.const 2)))
             (drop (block $not_float (result (ref eq))
                (local.set $fa'
                   (br_on_cast_fail $not_float (ref eq) (ref $float_array)
                      (array.get $block (local.get $b) (i32.const 1))))
                (local.set $len (array.len (local.get $fa')))
                (array.copy $float_array $float_array
                   (local.get $fa) (local.get $i)
                   (local.get $fa') (i32.const 0)
                   (local.get $len))
                (local.set $i (i32.add (local.get $i) (local.get $len)))
                (br $fill)))
             (br $fill))))
      (local.get $fa))

   (func (export "caml_uniform_array_concat")
         (export "caml_uniform_array_concat_local")
      (param $vl (ref eq)) (result (ref eq))
      (local $i i32) (local $len i32)
      (local $l (ref eq)) (local $v (ref eq))
      (local $b (ref $block))
      (local $a (ref $block)) (local $a' (ref $block))
      (local.set $l (local.get $vl))
      (local.set $len (i32.const 0))
      (loop $compute_length
         (drop (block $exit (result (ref eq))
            (local.set $b
               (br_on_cast_fail $exit (ref eq) (ref $block) (local.get $l)))
            (local.set $v (array.get $block (local.get $b) (i32.const 1)))
            (local.set $len
               (i32.add (local.get $len)
                  (i32.sub
                     (array.len (ref.cast (ref $block) (local.get $v)))
                     (i32.const 1))))
            (local.set $l (array.get $block (local.get $b) (i32.const 2)))
            (br $compute_length))))
      (local.set $a
         (array.new $block (ref.i31 (i32.const 0))
            (i32.add (local.get $len) (i32.const 1))))
      (local.set $l (local.get $vl))
      (local.set $i (i32.const 1))
      (loop $fill
         (drop (block $exit (result (ref eq))
             (local.set $b
                (br_on_cast_fail $exit (ref eq) (ref $block)
                   (local.get $l)))
             (local.set $a'
                (ref.cast (ref $block)
                   (array.get $block (local.get $b) (i32.const 1))))
             (local.set $len
                (i32.sub (array.len (local.get $a')) (i32.const 1)))
             (array.copy $block $block
                (local.get $a) (local.get $i)
                (local.get $a') (i32.const 1)
                (local.get $len))
             (local.set $i (i32.add (local.get $i) (local.get $len)))
             (local.set $l (array.get $block (local.get $b) (i32.const 2)))
             (br $fill))))
      (local.get $a))

   (func $caml_floatarray_blit (export "caml_floatarray_blit")
      (param $a1 (ref eq)) (param $i1 (ref eq))
      (param $a2 (ref eq)) (param $i2 (ref eq))
      (param $vlen (ref eq))
      (result (ref eq))
      (local $len i32)
      (@if $portable-int
      (@then
         (local.set $len (call $int_val_32_exn (local.get $vlen)
                            (global.get $Array_blit))))
      (@else
      (local.set $len (i31.get_s (ref.cast (ref i31) (local.get $vlen))))
      ))
      (@if $portable-int
      (@then
         (if (local.get $len)
            (then
               (array.copy $float_array $float_array
                  (ref.cast (ref $float_array) (local.get $a2))
                  (call $int_val_32_exn (local.get $i2)
                     (global.get $Array_blit))
                  (ref.cast (ref $float_array) (local.get $a1))
                  (call $int_val_32_exn (local.get $i1)
                     (global.get $Array_blit))
                  (local.get $len)))))
      (@else
      (if (local.get $len)
         (then
            (array.copy $float_array $float_array
               (ref.cast (ref $float_array) (local.get $a2))
               (i31.get_s (ref.cast (ref i31) (local.get $i2)))
               (ref.cast (ref $float_array) (local.get $a1))
               (i31.get_s (ref.cast (ref i31) (local.get $i1)))
               (local.get $len))))
      ))
      (ref.i31 (i32.const 0)))

   ;; The blit of arrays of unboxed numbers (see above), which libraries do
   ;; with [caml_array_blit].
   (func $unboxed_array_blit
      (param $a1 (ref eq)) (param $i1 i32) (param $a2 (ref eq)) (param $i2 i32)
      (param $len i32)
      (local $s64 (ref $unboxed_i64_array))
      (local $s32 (ref $unboxed_i32_array))
      (local $sf32 (ref $unboxed_f32_array))
      (local $s16 (ref $unboxed_i16_array))
      (drop (block $not_i64 (result (ref eq))
         (local.set $s64
            (br_on_cast_fail $not_i64 (ref eq) (ref $unboxed_i64_array)
               (local.get $a1)))
         (array.copy $unboxed_i64_array $unboxed_i64_array
            (ref.cast (ref $unboxed_i64_array) (local.get $a2)) (local.get $i2)
            (local.get $s64) (local.get $i1) (local.get $len))
         (return)))
      (drop (block $not_i32 (result (ref eq))
         (local.set $s32
            (br_on_cast_fail $not_i32 (ref eq) (ref $unboxed_i32_array)
               (local.get $a1)))
         (array.copy $unboxed_i32_array $unboxed_i32_array
            (ref.cast (ref $unboxed_i32_array) (local.get $a2)) (local.get $i2)
            (local.get $s32) (local.get $i1) (local.get $len))
         (return)))
      (drop (block $not_f32 (result (ref eq))
         (local.set $sf32
            (br_on_cast_fail $not_f32 (ref eq) (ref $unboxed_f32_array)
               (local.get $a1)))
         (array.copy $unboxed_f32_array $unboxed_f32_array
            (ref.cast (ref $unboxed_f32_array) (local.get $a2)) (local.get $i2)
            (local.get $sf32) (local.get $i1) (local.get $len))
         (return)))
      (drop (block $not_i16 (result (ref eq))
         (local.set $s16
            (br_on_cast_fail $not_i16 (ref eq) (ref $unboxed_i16_array)
               (local.get $a1)))
         (array.copy $unboxed_i16_array $unboxed_i16_array
            (ref.cast (ref $unboxed_i16_array) (local.get $a2)) (local.get $i2)
            (local.get $s16) (local.get $i1) (local.get $len))
         (return)))
      (array.copy $unboxed_i8_array $unboxed_i8_array
         (ref.cast (ref $unboxed_i8_array) (local.get $a2)) (local.get $i2)
         (ref.cast (ref $unboxed_i8_array) (local.get $a1)) (local.get $i1)
         (local.get $len)))

   (func (export "caml_array_blit")
      (param $a1 (ref eq)) (param $i1 (ref eq))
      (param $a2 (ref eq)) (param $i2 (ref eq))
      (param $vlen (ref eq))
      (result (ref eq))
      (local $len i32)
      (@if $portable-int
      (@then
         (local.set $len (call $int_val_32_exn (local.get $vlen)
                            (global.get $Array_blit))))
      (@else
      (local.set $len (i31.get_s (ref.cast (ref i31) (local.get $vlen))))
      ))
      (if (i32.eqz (ref.test (ref $block) (local.get $a1)))
         (then
            (if (i32.ge_s (call $caml_unboxed_array_length (local.get $a1))
                   (i32.const 0))
               (then
                  (call $unboxed_array_blit
                     (local.get $a1) (call $small_int_val (local.get $i1))
                     (local.get $a2) (call $small_int_val (local.get $i2))
                     (local.get $len))
                  (return (ref.i31 (i32.const 0)))))))
      (@if $portable-int
      (@then
         (if (local.get $len)
            (then
               (if (ref.test (ref $float_array) (local.get $a1))
                  (then
                     (return_call $caml_floatarray_blit
                        (local.get $a1) (local.get $i1)
                        (local.get $a2) (local.get $i2) (local.get $vlen)))
                  (else
                     (array.copy $block $block
                        (ref.cast (ref $block) (local.get $a2))
                        (i32.add
                           (call $int_val_32_exn (local.get $i2) (global.get $Array_blit)) (i32.const 1))
                        (ref.cast (ref $block) (local.get $a1))
                        (i32.add
                           (call $int_val_32_exn (local.get $i1) (global.get $Array_blit)) (i32.const 1))
                        (local.get $len)))))))
      (@else
      (if (local.get $len)
         (then
            (if (ref.test (ref $float_array) (local.get $a1))
               (then
                  (return_call $caml_floatarray_blit
                     (local.get $a1) (local.get $i1)
                     (local.get $a2) (local.get $i2) (local.get $vlen)))
               (else
                  (array.copy $block $block
                     (ref.cast (ref $block) (local.get $a2))
                     (i32.add
                        (i31.get_s
                           (ref.cast (ref i31) (local.get $i2))) (i32.const 1))
                     (ref.cast (ref $block) (local.get $a1))
                     (i32.add
                        (i31.get_s
                           (ref.cast (ref i31) (local.get $i1))) (i32.const 1))
                     (local.get $len))))))
      ))
      (ref.i31 (i32.const 0)))

   (func (export "caml_array_fill")
      (param $a (ref eq)) (param $i (ref eq)) (param $vlen (ref eq))
      (param $v (ref eq)) (result (ref eq))
      (local $len i32)
      (local $pos i32)

      (@if $portable-int
      (@then
         (local.set $len  (call $nonneg_int_val_exn (local.get $vlen) (global.get $Array_fill))))
      (@else
      (local.set $len (i31.get_u (ref.cast (ref i31) (local.get $vlen))))
      ))
      (local.set $pos
         (@if $portable-int
         (@then (call $nonneg_int_val_exn (local.get $i) (global.get $Array_fill)))
         (@else (i31.get_u (ref.cast (ref i31) (local.get $i))))
         ))
         (if $done (local.get $len)
            (then
               (drop (block $not_block (result (ref eq))
                  (array.fill $block
                     (br_on_cast_fail $not_block (ref eq) (ref $block)
                        (local.get $a))
                     (i32.add (local.get $pos) (i32.const 1))
                     (local.get $v)
                     (local.get $len))
                  (br $done)))
               (array.fill $float_array
                  (ref.cast (ref $float_array) (local.get $a))
                  (local.get $pos)
                  (struct.get $float 0 (ref.cast (ref $float) (local.get $v)))
                  (local.get $len))))
      (ref.i31 (i32.const 0)))

   (func (export "caml_floatarray_fill")
      (param $a (ref eq)) (param $i (ref eq)) (param $vlen (ref eq))
      (param $v (ref eq)) (result (ref eq))
      (local $len i32)
      (@if $portable-int
      (@then
         (local.set $len (call $nonneg_int_val_exn (local.get $vlen)
                            (global.get $Array_fill))))
      (@else
      (local.set $len (i31.get_u (ref.cast (ref i31) (local.get $vlen))))
      ))
      (@if $portable-int
      (@then
         (if (local.get $len)
            (then
               (array.fill $float_array
                  (ref.cast (ref $float_array) (local.get $a))
                  (call $nonneg_int_val_exn (local.get $i)
                     (global.get $Array_fill))
                  (struct.get $float 0 (ref.cast (ref $float) (local.get $v)))
                  (local.get $len)))))
      (@else
      (if (local.get $len)
         (then
            (array.fill $float_array
               (ref.cast (ref $float_array) (local.get $a))
               (i31.get_u (ref.cast (ref i31) (local.get $i)))
               (struct.get $float 0 (ref.cast (ref $float) (local.get $v)))
               (local.get $len))))
      ))
      (ref.i31 (i32.const 0)))
)
