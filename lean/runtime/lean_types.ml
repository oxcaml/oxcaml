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

(* Formats a number for an error message. The number is written in decimal
   unless it is so large that the conversion, which is quadratic, would be slow
   and the message long. *)
let describe_number (n : Lean_nat.lean_int) =
  let bits =
    1
    + Lean_nat.small_nat_to_int
        (Lean_nat.lean_nat_log2 (Lean_nat.lean_nat_abs n))
  in
  if bits <= 1024
  then Lean_nat.int_to_decimal n
  else
    Printf.sprintf "a %snumber of %d bits"
      (if Lean_nat.int_is_neg n then "negative " else "")
      bits

module Nat = struct
  type t = Lean_nat.nat

  let of_int n =
    if n < 0
    then
      invalid_arg
        (Printf.sprintf
           "Lean_types.Nat.of_int: expected a nonnegative integer, got %d" n)
    else Lean_nat.nat_of_int n

  let to_int_opt = Lean_nat.nat_to_int_opt

  let to_string = Lean_nat.nat_to_decimal

  let to_int n =
    match to_int_opt n with
    | Some n -> n
    | None ->
      failwith
        (Printf.sprintf "Lean_types.Nat.to_int: %s outside 0..%d"
           (describe_number (Lean_nat.lean_nat_to_int n))
           max_int)

  let of_string = Lean_nat.nat_of_decimal
end

module Int = struct
  type t = Lean_nat.lean_int

  let of_int = Lean_nat.int_of_int

  let to_int_opt = Lean_nat.int_to_int_opt

  let to_string = Lean_nat.int_to_decimal

  let to_int n =
    match to_int_opt n with
    | Some n -> n
    | None ->
      failwith
        (Printf.sprintf "Lean_types.Int.to_int: %s outside %d..%d"
           (describe_number n) min_int max_int)

  let of_string = Lean_nat.int_of_decimal
end

module Char = struct
  type t = Uchar.t
end

(* Raises the error of [get] for an out-of-bounds index. *)
let index_out_of_bounds what i length =
  invalid_arg
    (Printf.sprintf
       "Lean_types.%s.get: index %d, length %d (expected 0 <= %d < %d)" what i
       length i length)

(* A Lean array is a block with tag zero, regardless of the type of its
   elements. It is never a flat float array. *)
module Array = struct
  type 'a t = Lean_array.t

  let length = Lean_array.size

  let get (a : 'a t) i : 'a =
    if i < 0 || i >= Lean_array.size a
    then index_out_of_bounds "Array" i (Lean_array.size a)
    else Obj.obj (Lean_value.to_obj (Lean_array.get a i))

  let of_list (l : 'a list) : 'a t =
    Lean_array.of_list (Obj.magic l : Lean_value.t list)

  let to_list (a : 'a t) : 'a list =
    (Obj.magic (Lean_array.to_list a : Lean_value.t list) : 'a list)
end

module Byte_array = struct
  module B = Lean_sarray.Byte_array

  type t = B.t

  let length = Lean_sarray.size

  let get t i =
    if i < 0 || i >= length t
    then index_out_of_bounds "Byte_array" i (length t)
    else B.get t i

  let to_bytes = B.to_buffer

  let of_bytes bytes = B.of_buffer (Bytes.copy bytes)
end

module Float_array = struct
  module F = Lean_sarray.Float_array

  type t = F.t

  let length = Lean_sarray.size

  let get t i =
    if i < 0 || i >= length t
    then index_out_of_bounds "Float_array" i (length t)
    else F.get t i

  let to_floatarray = F.to_buffer

  let of_floatarray floats = F.of_buffer (Float.Array.copy floats)
end

module Thunk = struct
  type 'a t = Lean_value.t
end

module Task = struct
  type 'a t = Lean_value.t
end

module Program = struct
  (* Lean code recurses deeply and each minor collection scans the whole stack,
     so reducing the number of minor collections helps. *)
  let minor_heap_words = 8 * 1024 * 1024

  (* [Minor_heap_def] in the OxCaml runtime ([runtime/caml/config.h]). A size
     set at link time can only be detected by comparison with this value. *)
  let default_minor_heap_words = 1024 * 1024

  let minor_heap_size_set () =
    (Gc.get ()).minor_heap_size <> default_minor_heap_words
    || List.exists
         (fun var ->
           match Sys.getenv_opt var with
           | None -> false
           | Some params ->
             List.exists
               (String.starts_with ~prefix:"s=")
               (String.split_on_char ',' params))
         ["OCAMLRUNPARAM"; "CAMLRUNPARAM"]

  (* Lean aborts a program whose stack overflows, with the message printed by
     [Lean_exit.stack_overflow]. It terminates a program that runs out of memory
     with an internal panic. *)
  let report_uncaught exn backtrace =
    match exn with
    | Stack_overflow -> Lean_exit.stack_overflow ()
    | Out_of_memory -> Lean_exit.internal_panic "out of memory"
    | _ -> Printexc.default_uncaught_exception_handler exn backtrace

  let start_tasks () =
    Lean_runtime.lean_io_mark_end_initialization ();
    Lean_runtime.lean_init_task_manager ()

  let start_in_host () =
    Lean_io.keep_signals ();
    start_tasks ()

  let start () =
    Printexc.Safe.set_uncaught_exception_handler report_uncaught;
    Sys.Safe.set_signal Sys.sigpipe Signal_ignore;
    Sys.Safe.set_signal Sys.sigchld Signal_default;
    if not (minor_heap_size_set ())
    then Gc.set { (Gc.get ()) with minor_heap_size = minor_heap_words };
    start_tasks ()

  (* Before reporting an uncaught exception, [Printexc] runs the functions
     registered with [at_exit]. These include [Lean_task.finalize], which waits
     for the tasks. In Lean, a [main] that fails does not wait for the tasks. A
     stack overflow is an asynchronous exception, which can only be caught with
     [Sys.with_async_exns]. *)
  let run main =
    match Sys.with_async_exns main with
    | () -> ()
    | exception Stack_overflow -> Lean_exit.stack_overflow ()
    | exception Out_of_memory -> Lean_exit.internal_panic "out of memory"
    | exception exn ->
      let backtrace = Printexc.get_raw_backtrace () in
      ignore (Lean_exit.claim_exit () : bool);
      Printexc.raise_with_backtrace exn backtrace

  (* The [main] function generated by Lean waits for the tasks before it reports
     the error. A task that ends the process during that wait does so before the
     error is reported. *)
  let uncaught_error message =
    Lean_runtime.lean_finalize_task_manager ();
    Lean_exit.uncaught_error message

  let arguments () =
    match Stdlib.Array.to_list Sys.argv with
    | [] -> []
    | _program :: arguments -> List.map Lean_io.make_valid_utf_8 arguments
end
