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

type ('a : any) t : (value_or_null & bits64) & word =
  'a slice = private #{ ptr : 'a Ptr.t; len : nativeint_u }

external of_parts
  : ('a : any). (#('a Ptr.t * nativeint_u)[@local_opt]) -> ('a t[@local_opt])
  = "%identity"

let[@zero_alloc] unsafe_of_ptr ptr ~len = of_parts #(ptr, len)

external nativeint_u_of_int : int -> nativeint_u = "%nativeint#_of_int"

let[@zero_alloc] of_addr addr =
  unsafe_of_ptr (Addr.to_ptr addr) ~len:(nativeint_u_of_int 1)

let[@zero_alloc] of_array (type a : value mod non_float) (arr : a array) : a t =
  unsafe_of_ptr
    (Ptr.of_idx arr (Idx_mut.unsafe_create_into_array 0))
    ~len:(nativeint_u_of_int (Array.length arr))
