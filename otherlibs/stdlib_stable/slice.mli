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

type ('a : any) t :
  (value_or_null & bits64) & word mod forkable unyielding many stateless
  with 'a
  = 'a slice = private #{ ptr : 'a Ptr.t; len : nativeint_u }

val unsafe_of_ptr : ('a : any). 'a Ptr.t -> len:nativeint_u -> 'a t
[@@zero_alloc]

val of_addr : ('a : any). 'a Addr.t -> 'a t
[@@zero_alloc]

val of_array : ('a : value mod non_float). 'a array -> 'a t
[@@zero_alloc]
