(******************************************************************************
 *                                  OxCaml                                    *
 *                                Jane Street                                 *
 * -------------------------------------------------------------------------- *
 *                               MIT License                                  *
 *                                                                            *
 * Copyright (c) 2026 Jane Street Group LLC                                   *
 * opensource-contacts@janestreet.com                                         *
 *                                                                            *
 * Permission is hereby granted, free of charge, to any person obtaining a    *
 * copy of this software and associated documentation files (the "Software"), *
 * to deal in the Software without restriction, including without limitation  *
 * the rights to use, copy, modify, merge, publish, distribute, sublicense,   *
 * and/or sell copies of the Software, and to permit persons to whom the      *
 * Software is furnished to do so, subject to the following conditions:       *
 *                                                                            *
 * The above copyright notice and this permission notice shall be included    *
 * in all copies or substantial portions of the Software.                     *
 *                                                                            *
 * THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR *
 * IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,   *
 * FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL    *
 * THE AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER *
 * LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING    *
 * FROM, OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER        *
 * DEALINGS IN THE SOFTWARE.                                                  *
 ******************************************************************************)

module Nat = struct
  type t = Lean_nat.nat

  let of_int n =
    if n < 0 then invalid_arg "Lean_types.Nat.of_int" else Lean_nat.nat_of_int n

  let to_int_opt = Lean_nat.to_int_opt

  let to_int n =
    match to_int_opt n with
    | Some n -> n
    | None -> failwith "Lean_types.Nat.to_int"

  let to_string = Lean_nat.nat_to_decimal

  let of_string = Lean_nat.nat_of_decimal
end

module Int = struct
  type t = Lean_nat.lean_int

  let of_int = Lean_nat.int_of_int

  let to_int_opt = Lean_nat.to_int_opt

  let to_int n =
    match to_int_opt n with
    | Some n -> n
    | None -> failwith "Lean_types.Int.to_int"

  let to_string = Lean_nat.int_to_decimal

  let of_string = Lean_nat.int_of_decimal
end

module Char = struct
  type t = Uchar.t
end

(* A Lean array is a block with tag zero, whatever its elements are: it is never
   a flat float array. *)
module Array = struct
  type 'a t = Lean_array.t

  let length = Lean_array.size

  let get (a : 'a t) i : 'a =
    if i < 0 || i >= Lean_array.size a
    then invalid_arg "Lean_types.Array.get"
    else Obj.obj (Lean_array.get a i)

  let of_list (l : 'a list) : 'a t = Lean_array.of_list (List.map Obj.repr l)

  let to_list (a : 'a t) : 'a list = List.map Obj.obj (Lean_array.to_list a)
end

module Byte_array = struct
  module B = Lean_sarray.Byte_array

  type t = B.t

  let length = Lean_sarray.size

  let get t i =
    if i < 0 || i >= length t
    then invalid_arg "Lean_types.Byte_array.get"
    else B.get t i

  let to_bytes t = Bytes.sub (B.buffer t) 0 (length t)

  let of_bytes bytes = B.of_buffer (Bytes.copy bytes)
end

module Float_array = struct
  module F = Lean_sarray.Float_array

  type t = F.t

  let length = Lean_sarray.size

  let get t i =
    if i < 0 || i >= length t
    then invalid_arg "Lean_types.Float_array.get"
    else F.get t i

  let to_floatarray t = Float.Array.sub (F.buffer t) 0 (length t)

  let of_floatarray floats = F.of_buffer (Float.Array.copy floats)
end

module Thunk = struct
  type 'a t = Obj.t
end

module Task = struct
  type 'a t = Obj.t
end

module Program = struct
  let minor_heap_words = 8 * 1024 * 1024

  let minor_heap_size_set () =
    List.exists
      (fun var ->
        match Sys.getenv_opt var with
        | None -> false
        | Some params ->
          List.exists
            (String.starts_with ~prefix:"s=")
            (String.split_on_char ',' params))
      ["OCAMLRUNPARAM"; "CAMLRUNPARAM"]

  (* Lean aborts a program whose stack overflows, with this message, and ends
     one that runs out of memory with an internal panic. *)
  let report_uncaught exn backtrace =
    match exn with
    | Stack_overflow ->
      (try
         prerr_string "\nStack overflow detected. Aborting.\n";
         flush stderr
       with _ -> ());
      Lean_nat.abort ()
    | Out_of_memory -> Lean_nat.internal_panic "out of memory"
    | _ -> Printexc.default_uncaught_exception_handler exn backtrace

  let start () =
    Printexc.Safe.set_uncaught_exception_handler report_uncaught;
    Sys.Safe.set_signal Sys.sigpipe Signal_ignore;
    if not (minor_heap_size_set ())
    then Gc.set { (Gc.get ()) with minor_heap_size = minor_heap_words };
    Lean_runtime.lean_io_mark_end_initialization ();
    Lean_runtime.lean_init_task_manager ()

  (* As [text] in lean_io.ml: each invalid sequence, which is a byte that does
     not start a character and the continuation bytes after it, becomes
     U+FFFD. *)
  let text bytes =
    if String.is_valid_utf_8 bytes
    then bytes
    else
      let size = String.length bytes in
      let buffer = Buffer.create (size + 8) in
      let rec valid pos =
        if pos < size
        then
          let decoded = String.get_utf_8_uchar bytes pos in
          if Uchar.utf_decode_is_valid decoded
          then (
            let length = Uchar.utf_decode_length decoded in
            Buffer.add_substring buffer bytes pos length;
            valid (pos + length))
          else (
            Buffer.add_utf_8_uchar buffer Uchar.rep;
            invalid (pos + 1))
      and invalid pos =
        if pos < size && Stdlib.Char.code bytes.[pos] land 0xc0 = 0x80
        then invalid (pos + 1)
        else valid pos
      in
      valid 0;
      Buffer.contents buffer

  let arguments () =
    match Stdlib.Array.to_list Sys.argv with
    | [] -> []
    | _program :: arguments -> List.map text arguments
end
