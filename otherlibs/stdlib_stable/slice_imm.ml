(**************************************************************************)
(*                                                                        *)
(*                                 OCaml                                  *)
(*                                                                        *)
(*                  Benjamin Peters, Jane Street, New York                *)
(*                                                                        *)
(*   Copyright 2026 Jane Street Group LLC                                 *)
(*                                                                        *)
(*   All rights reserved.  This file is distributed under the terms of    *)
(*   the GNU Lesser General Public License version 2.1, with the          *)
(*   special exception on linking described in the file LICENSE.          *)
(*                                                                        *)
(**************************************************************************)

type (+'a : any) t : (value_or_null & bits64) & word =
  'a slice_imm = private #{ ptr : 'a Ptr_imm.t; len : nativeint_u }

external of_parts
  : ('a : any).
  (#('a Ptr_imm.t * nativeint_u)[@local_opt]) -> ('a t[@local_opt])
  = "%identity"

let[@zero_alloc] unsafe_of_ptr ptr ~len = of_parts #(ptr, len)

external nativeint_u_of_int : int -> nativeint_u = "%nativeint#_of_int"

let[@zero_alloc] of_addr_imm addr =
  unsafe_of_ptr (Addr_imm.to_ptr addr) ~len:(nativeint_u_of_int 1)

let[@zero_alloc] of_iarray (type a : value mod non_float) (arr : a iarray)
    : a t =
  unsafe_of_ptr
    (Ptr_imm.of_idx arr (Idx_imm.unsafe_create_into_iarray 0))
    ~len:(nativeint_u_of_int (Iarray.length arr))
