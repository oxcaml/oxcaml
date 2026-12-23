(**************************************************************************)
(*                                                                        *)
(*                                 OCaml                                  *)
(*                                                                        *)
(*                       Aspen Smith, Jane Street                         *)
(*                                                                        *)
(*   Copyright 2026 Jane Street Group LLC                                 *)
(*                                                                        *)
(*   All rights reserved.  This file is distributed under the terms of    *)
(*   the GNU Lesser General Public License version 2.1, with the          *)
(*   special exception on linking described in the file LICENSE.          *)
(*                                                                        *)
(**************************************************************************)

open! Stdlib

(* See "Sharing local blocks between fibers" in runtime/caml/fiber.h. *)

type 'a t : value mod everything with 'a @@ global

(* [unsafe_expose] and [unsafe_use] allocate in the caller's region. *)

external unsafe_expose
  : 'a @ local -> 'a t @ local
  = "caml_stack_ptr_expose" [@@noalloc]

external unsafe_unexpose
  : 'a t -> unit
  = "caml_stack_ptr_unexpose" [@@noalloc]

external unsafe_use
  : 'a t -> 'a @ local
  = "caml_stack_ptr_use" [@@noalloc]

external unsafe_unuse : unit -> unit = "caml_stack_ptr_unuse" [@@noalloc]

let reraise exn =
  Printexc.raise_with_backtrace exn (Printexc.get_raw_backtrace ())

let expose v ~f =
  let t = unsafe_expose v in
  match f t with
  | result ->
    unsafe_unexpose t;
    result
  | exception exn ->
    unsafe_unexpose t;
    reraise exn

let use t ~f =
  let v = unsafe_use t in
  match f v with
  | result ->
    unsafe_unuse ();
    result
  | exception exn ->
    unsafe_unuse ();
    reraise exn
