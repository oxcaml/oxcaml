The types of all the arrays in the interface of the runtime specify the
type of their elements. OxCaml code that reads an element of an array at a
type different from that of the stored value is therefore ill typed, as is
code that treats the elements of an array as bytes or floats when they are
not.

  $ cat > elements_arrays.ml <<END
  > module R = struct
  >   include Lean_runtime
  >   external untag : int -> int# = "%untag_int"
  >   external unbox_float : float -> float# = "%unbox_float"
  >   let nat_of_int = Lean_nat.nat_of_int
  > end
  > let zero = R.nat_of_int 0
  > let first = R.lean_usize_of_nat zero
  > let bytes = R.lean_byte_array_replicate (R.nat_of_int 1) (R.untag 3)
  > let floats =
  >   R.lean_float_array_push (R.lean_mk_empty_float_array zero)
  >     (R.unbox_float 1.5)
  > let strings = R.lean_array_mk ["a"; "b"]
  > let entries = R.lean_io_read_dir "."
  > END
  $ cat elements_arrays.ml - > elements_typed.ml <<END
  > let (_ : int) =
  >   R.lean_array_fget_borrowed (R.lean_byte_array_data bytes) zero
  > let (_ : float) =
  >   R.lean_array_uget_borrowed (R.lean_float_array_data floats) first
  > let (_ : string R.lean_array) = R.lean_array_fswap strings zero zero
  > let (_ : R.byte_array) = R.lean_byte_array_mk (R.lean_byte_array_data bytes)
  > let (_ : R.float_array) =
  >   R.lean_float_array_mk (R.lean_float_array_data floats)
  > let (_ : (string * string) option) =
  >   Result.to_option (Result.map (fun a -> R.lean_array_fget a zero) entries)
  > END
  $ ocamlopt_lean -O3 -I _lean -c elements_typed.ml
  $ while IFS= read -r use; do
  >   { cat elements_arrays.ml; echo "let _ = $use"; } > elements_ill_typed.ml
  >   ocamlopt_lean -O3 -I _lean -c elements_ill_typed.ml > ill_typed.log 2>&1
  >   echo "exit $?"
  >   grep -o 'but an expression was expected of type' ill_typed.log
  > done <<END
  > (R.lean_array_fget_borrowed (R.lean_byte_array_data bytes) zero : string)
  > (R.lean_array_uget_borrowed (R.lean_float_array_data floats) first : string)
  > (R.lean_array_fswap strings zero zero : int R.lean_array)
  > R.lean_byte_array_mk strings
  > R.lean_float_array_mk strings
  > Result.map (fun a -> (R.lean_array_fget_borrowed a zero : int)) entries
  > END
  exit 2
  but an expression was expected of type
  exit 2
  but an expression was expected of type
  exit 2
  but an expression was expected of type
  exit 2
  but an expression was expected of type
  exit 2
  but an expression was expected of type
  exit 2
  but an expression was expected of type
