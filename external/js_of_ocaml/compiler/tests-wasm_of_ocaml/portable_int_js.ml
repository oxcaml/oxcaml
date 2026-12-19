(* With --enable portable-int, OCaml integers that do not fit in 31 bits are
   boxed. They must be converted from and to JavaScript numbers at the
   boundary, as integers that fit in 31 bits are. Integers beyond JavaScript's
   safe integer range (2^53 - 1) are rejected rather than rounded. *)

open Js_of_ocaml

external nativeint_of_js : Js.Unsafe.any -> nativeint = "caml_js_to_nativeint"

external nativeint_to_js : nativeint -> Js.Unsafe.any = "caml_js_from_nativeint"

let describe : Js.Unsafe.any -> string =
 fun x ->
  Js.to_string
    (Js.Unsafe.fun_call (Js.Unsafe.pure_js_expr "(x => typeof x + ':' + x)") [| x |])

let () =
  let big = Sys.opaque_identity ((1 lsl 40) + 3) in
  print_endline (describe (Js.Unsafe.inject big));
  print_endline (describe (Js.Unsafe.inject (-big)));
  let n : int = Js.Unsafe.eval_string "2**40 + 7" in
  Printf.printf "%d\n" (n + 1);
  let n : int = Js.Unsafe.eval_string "-(2**31)" in
  Printf.printf "%d\n" (n - 1);
  Printf.printf "%.1f\n" (Js.float_of_number (Js.Unsafe.eval_string "2**40 + 0.5"));
  let z = Js.float_of_number (Js.Unsafe.eval_string "-0") in
  print_endline (if Float.sign_bit z then "-0" else "0");
  let s : Js.js_string Js.t =
    Js.Unsafe.meth_call
      (Js.string "hello")
      "slice"
      [| Js.Unsafe.inject 1; Js.Unsafe.inject (Sys.opaque_identity (1 lsl 40)) |]
  in
  print_endline (Js.to_string s);
  Printf.printf "%nd\n" (nativeint_of_js (Js.Unsafe.eval_string "2**40 + 3"));
  print_endline (describe (nativeint_to_js (Sys.opaque_identity 0x10000000003n)));
  let max_safe = Sys.opaque_identity ((1 lsl 53) - 1) in
  let n : int = Js.Unsafe.eval_string "2**53 - 1" in
  Printf.printf "%d\n" (n - 1);
  print_endline (describe (Js.Unsafe.eval_string "2**53"));
  Printf.printf "%.0f\n" (Js.float_of_number (Js.Unsafe.eval_string "1e16"));
  print_endline (describe (Js.Unsafe.inject max_safe));
  print_endline (describe (Js.Unsafe.inject (-max_safe)));
  let max_safe_n = Sys.opaque_identity (Nativeint.of_int max_safe) in
  print_endline (describe (nativeint_to_js max_safe_n));
  print_endline (describe (nativeint_to_js (Nativeint.neg max_safe_n)));
  let rejected f =
    match f () with
    | (_ : string) -> print_endline "not rejected"
    | exception Invalid_argument msg -> print_endline ("Invalid_argument: " ^ msg)
  in
  rejected (fun () -> describe (Js.Unsafe.inject (max_safe + 1)));
  rejected (fun () -> describe (Js.Unsafe.inject (-max_safe - 1)));
  rejected (fun () -> describe (Js.Unsafe.inject max_int));
  rejected (fun () -> describe (Js.Unsafe.inject min_int));
  rejected (fun () -> describe (nativeint_to_js (Nativeint.succ max_safe_n)));
  rejected (fun () ->
    describe (nativeint_to_js (Nativeint.pred (Nativeint.neg max_safe_n))))
