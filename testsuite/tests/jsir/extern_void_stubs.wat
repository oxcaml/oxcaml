(import "env" "portable_int_val"
   (func $portable_int_val (param (ref eq)) (result i64)))
(import "env" "val_portable_int"
   (func $val_portable_int (param i64) (result (ref eq))))

(func $check (param $v (ref eq)) (param $expected i64)
   (if (i64.ne (call $portable_int_val (local.get $v)) (local.get $expected))
      (then (unreachable))))

(func (export "void_to_void") (result (ref eq))
   (ref.i31 (i32.const 0)))

(func (export "void_to_seven") (result (ref eq))
   (call $val_portable_int (i64.const 7)))

(func (export "seven_to_void") (param $seven (ref eq)) (result (ref eq))
   (call $check (local.get $seven) (i64.const 7))
   (ref.i31 (i32.const 0)))

(func (export "six_to_seven") (param $six (ref eq)) (result (ref eq))
   (call $check (local.get $six) (i64.const 6))
   (call $val_portable_int (i64.const 7)))

(func (export "six_to_seven_to_eight")
   (param $six (ref eq)) (param $seven (ref eq)) (result (ref eq))
   (call $check (local.get $six) (i64.const 6))
   (call $check (local.get $seven) (i64.const 7))
   (call $val_portable_int (i64.const 8)))
