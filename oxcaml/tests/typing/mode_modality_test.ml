(* Operations on modalities of [Mode.Modality] that the type checker uses little
   or not at all. Each line gives the case, the expected result (with the reason
   when it isn't obvious) and the actual result. The solver state is restored
   after each case. *)

[@@@ocaml.warning "-18"]

open Mode
module W = With_regionality
module M = Modality

let check name ~expected f =
  let s = Btype.snapshot () in
  let actual = Fun.protect ~finally:(fun () -> Btype.backtrack s) f in
  Printf.printf "%s: expected %s, got %s\n" name expected actual

let b = string_of_bool

let () =
  (* A meet (resp. join) with the minimum (resp. maximum) is constant, with the
     maximum (resp. minimum) the identity. *)
  check "is_constant of meet with portable on portability" ~expected:"true"
    (fun () ->
      b (M.Per_axis.is_constant (Comonadic Portability) (Meet_const Portable)));
  check "is_constant of meet with nonportable on portability" ~expected:"false"
    (fun () ->
      b
        (M.Per_axis.is_constant (Comonadic Portability) (Meet_const Nonportable)));
  check "is_constant of join with contended on contention" ~expected:"true"
    (fun () ->
      b (M.Per_axis.is_constant (Monadic Contention) (Join_const Contended)));
  check "is_constant of join with uncontended on contention" ~expected:"false"
    (fun () ->
      b (M.Per_axis.is_constant (Monadic Contention) (Join_const Uncontended)))

(* The modality inferred for a value of mode [mode] in a module of mode
   [md_mode]. *)
let inferred ~md_mode ~mode =
  M.infer ~md_mode:(W.of_const md_mode) ~mode:(W.of_const mode)

let print_error (M.Error (ax, { left; right })) =
  Format_doc.asprintf "%a is not below %a" (M.Per_axis.print ax) left
    (M.Per_axis.print ax) right

let result = function Ok () -> "ok" | Error e -> print_error e

let equate_result = function Ok () -> "ok" | Error (_, e) -> print_error e

let legacy = W.Const.legacy

let () =
  (* On a monadic axis, the inferred modality joins with the mode of the value:
     a contended value in an uncontended module needs [contended]. *)
  let contended = { legacy with contention = Contention.Const.Contended } in
  check "sub of the modality inferred for a contended value and the identity"
    ~expected:"contended is not below uncontended (the identity)" (fun () ->
      result
        (M.sub
           (inferred ~md_mode:legacy ~mode:contended)
           (M.of_const M.Const.id)));
  (* On a comonadic axis, the inferred modality is exactly the mode of the
     value: a nonportable value can't have the [portable] modality. *)
  let portable_id =
    M.Const.id |> M.Const.set (Comonadic Portability) (Meet_const Portable)
  in
  check "sub of the modality inferred for a nonportable value and portable"
    ~expected:"nonportable is not below portable" (fun () ->
      result
        (M.sub (inferred ~md_mode:legacy ~mode:legacy) (M.of_const portable_id)));
  check "equate of the identity and portable"
    ~expected:"nonportable is not below portable" (fun () ->
      equate_result (M.equate (M.of_const M.Const.id) (M.of_const portable_id)));
  check "equate of portable and portable" ~expected:"ok" (fun () ->
      equate_result (M.equate (M.of_const portable_id) (M.of_const portable_id)))
