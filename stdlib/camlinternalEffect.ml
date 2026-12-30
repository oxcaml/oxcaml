(**************************************************************************)
(*                                                                        *)
(*                                 OCaml                                  *)
(*                                                                        *)
(*   All rights reserved.  This file is distributed under the terms of    *)
(*   the GNU Lesser General Public License version 2.1, with the          *)
(*   special exception on linking described in the file LICENSE.          *)
(*                                                                        *)
(**************************************************************************)

open! Stdlib

(* Wrap a raw runtime continuation in the atomic shim expected by
   [Stdlib.Effect]. *)
let[@inline] alloc_cont k = Atomic.make (Obj.repr k)

(* Envelope for handled effects that cross an ordinary handler or a C callback
   barrier, and for all handled effects in bytecode, JavaScript, and
   WebAssembly. Its constructor stays private to this module so [Stdlib.Effect]
   code cannot forge an envelope or match it and resume the continuation with
   the wrong type. *)
type _ eff += Handled_effect_envelope : Obj.t * Obj.t -> Obj.t eff

external register_named_value : string -> 'a -> unit
  = "caml_register_named_value"

let () =
  register_named_value "Effect.Handled_effect_envelope"
    (Obj.field
       (Obj.repr (Handled_effect_envelope (Obj.repr (), Obj.repr ())))
       0)

let[@inline] unwrap_handled_effect_envelope (type a) (e : a eff)
  : #(bool * Obj.t * Obj.t) =
  match (Obj.magic e : Obj.t eff) with
  | Handled_effect_envelope (h, op) -> #(true, h, op)
  | _ -> #(false, Obj.repr (), Obj.repr ())
