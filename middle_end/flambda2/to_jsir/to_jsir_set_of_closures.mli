(******************************************************************************
 *                                  OxCaml                                    *
 *                           Leo Lee, Jane Street                             *
 * -------------------------------------------------------------------------- *
 *                               MIT License                                  *
 *                                                                            *
 * Copyright (c) 2025 Jane Street Group LLC                                   *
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

open! Jsoo_imports.Import

(** Translation of Flambda [Set_of_closures.t] into JSIR.

    A JSIR closure does not store Flambda slots. Instead, each piece of Flambda
    code is bound once (where the code is defined) to a JSIR function [fn]:
    - [Shared]: the code does not use [my_closure]. [fn] is the closure itself
      and is reused by every set of closures containing the code.
    - [Uninstantiated]: [fn] is an "uninstantiated closure", a JSIR function
      that takes an "environment" block and returns a new closure for a specific
      set of closures. Applying [fn] to an environment "instantiates" the
      closure.

    An environment is a JSIR block holding the slots of one set of closures,
    with each live slot at its offset in [Exported_offsets]. This makes it so
    that every compilation unit agrees on the layout without knowing which slots
    a given piece of code reads.

    To instantiate a set of closures containing [Uninstantiated] code:
    - allocate its environment with the values of its value slots;
    - apply each uninstantiated closure to the environment;
    - emit "patches" ([Set_field] instructions) writing any projected sibling
      closures (and, in static cycles, deferred value slots) into the
      environment. The environment block is mutable only when there are patches.
*)

(** Translate a dynamically allocated [Set_of_closures.t], allocating its
    environment, instantiating its closures, emitting its patches, and binding
    [bound_vars] in [env]. *)
val dynamic_set_of_closures :
  env:To_jsir_env.t ->
  res:To_jsir_result.t ->
  bound_vars:Bound_var.t list ->
  Set_of_closures.t ->
  To_jsir_env.t * To_jsir_result.t

(** Pre-register the closure symbols of a statically allocated
    [Set_of_closures.t] in [env] without emitting instructions. Also records the
    set of closures in [env] for static slot projections. *)
val add_closure_symbols :
  env:To_jsir_env.t ->
  closure_symbols:Symbol.t Function_slot.Lmap.t ->
  Set_of_closures.t ->
  To_jsir_env.t

(** Instantiate a statically allocated [Set_of_closures.t]. Value slots naming a
    symbol in [symbols_in_cycle] are left as placeholders and returned among the
    environment patches for the caller to emit once the cycle's definitions are
    in place. *)
val static_set_of_closures :
  env:To_jsir_env.t ->
  res:To_jsir_result.t ->
  symbols_in_cycle:Symbol.Set.t ->
  closure_symbols:Symbol.t Function_slot.Lmap.t ->
  Set_of_closures.t ->
  To_jsir_result.t * Jsir.instr list

(** The locations of the closures of a statically allocated [Set_of_closures.t],
    for its closure symbols. Closures without a location are left out. *)
val closure_symbol_locs :
  env:To_jsir_env.t ->
  closure_symbols:Symbol.t Function_slot.Lmap.t ->
  Set_of_closures.t ->
  Parse_info.t Symbol.Map.t
