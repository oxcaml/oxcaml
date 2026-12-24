(******************************************************************************
 *                                  OxCaml                                    *
 *                               Jane Street                                  *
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

module FC = Fdo_counter
module String = Misc.Stdlib.String

(* Note: calls and switches that the translation introduces when going to
   Flambda (e.g. bounds checks) get no counters of their own, apart from the
   dispatch on whether a variant is an immediate, which gets some of its
   [Lambda] switch's (see [Lambda_to_flambda.cps_switch]). Those it first
   creates in Lambda (e.g. the tests of a string switch, or the loops of
   [Array.blit]) are numbered like the source's (see [Fdo_body_hash]). *)

type t =
  { function_ : FC.Function.t;
    body_hash : FC.Body_hash.t;
        (** The body hash of the current function (which guards the indices we
            put on the counters). *)
    mutable next_index : int;
        (** For a position in the lambda body of the current function *)
    module_call_indices : int String.Tbl.t
        (** The next index of the calls that bind a module-level result, by the
            path of the binding. *)
  }

let create ~function_ ~body_hash =
  { function_;
    body_hash;
    next_index = 0;
    module_call_indices = String.Tbl.create 3
  }

let entry_annotation t =
  Fdo_annotation.With_body_hash.create
    ~annotation:
      (Fdo_annotation.singleton
         (FC.of_position (FC.Position.create_function_entry t.function_)))
    ~body_hash:(Some t.body_hash)

let fresh_index t =
  let index = t.next_index in
  t.next_index <- index + 1;
  index

(* CR yusumez: Scopes don't tell functor applications apart from other calls:
   the calls of the unbound items ([let () = ...], [let _ = ...]) of a named
   submodule or functor body are also numbered under the module's binder, so
   inserting one shifts the counters of the others. Only functor applications
   should be module-level calls, which needs [Translmod] to mark them in
   [Lambda]. *)

(* [Some path] if [loc] is that of a call that binds a module-level result with
   scope path [path] (see [Fdo_counter_identity] for why we care). *)
let module_level_call_binding (loc : Lambda.scoped_location) =
  match loc with
  | Loc_unknown -> None
  | Loc_known { scopes; loc = _ } -> (
    match scopes with
    | Cons { item = Sc_module_definition; name; prev; _ } ->
      let is_compilation_unit =
        match prev with Empty -> true | Cons _ -> false
      in
      if
        String.equal name "" (* as in [let module _ = ...] *)
        || is_compilation_unit
        (* as in [let () = ...], [include F (X)] or [module _ = F (X)], etc.
           which live in the toplevel *)
      then None
      else
        Some
          (Debuginfo.Scoped_location.string_of_scopes ~include_zero_alloc:false
             scopes)
    | Empty
    | Cons
        { item =
            ( Sc_anonymous_function | Sc_value_definition | Sc_class_definition
            | Sc_method_definition | Sc_partial_or_eta_wrapper | Sc_lazy
            | Sc_compiler_generated );
          _
        } ->
      None)

let call t loc =
  let position =
    match module_level_call_binding loc with
    | None ->
      FC.Position.create_call ~function_:t.function_ ~body_hash:t.body_hash
        ~index:(fresh_index t)
    | Some path ->
      (* Multiple calls can have the same binder, e.g. [module M = F (G (X))] *)
      (* CR-someday yusumez: No body hash guards these indices, so e.g. swapping
         [F] and [G] above swaps their counters. Shadowing bindings of a module
         (e.g. [module M = F (X)] then [module M = G (M)]) also share their
         binder, so inserting a call in the first shifts the counters of the
         second. Telling them apart needs [Translmod] to mark the bindings. *)
      let index =
        Option.value (String.Tbl.find_opt t.module_call_indices path) ~default:0
      in
      String.Tbl.replace t.module_call_indices path (index + 1);
      let binder = FC.Name.create ~name_str:path ~discriminator:0 in
      FC.Position.create_module_level_call ~function_:t.function_ ~binder ~index
  in
  FC.of_position position

let branches t n =
  let first_index = t.next_index in
  t.next_index <- first_index + n;
  Array.init n (fun i ->
      FC.Position.create_branch ~function_:t.function_ ~body_hash:t.body_hash
        ~index:(first_index + i)
      |> FC.of_position |> Fdo_annotation.singleton)
