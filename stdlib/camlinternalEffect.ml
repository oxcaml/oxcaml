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
