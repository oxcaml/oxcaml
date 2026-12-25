(******************************************************************************
 *                                  OxCaml                                    *
 *                                Jane Street                                 *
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

(*= OxCaml-Written-By: ai:fable-5.2, ai:opus-5.5
    OxCaml-Review-Status: ai:astra-6.3:high, ai:fable-5.2:xhigh *)

(** The facts recorded during the translation of a unit. They are complete once
    all the code of the unit has been translated. *)

(** The accumulator of a unit. It is mutable: the functions below that record a
    fact change it. *)
type t

(** An accumulator for the given unit, with nothing recorded. *)
val create : Compilation_unit.t -> t

(** {1 Erased values} *)

(** The representation of the values that Lean erases (types and proofs). This
    is a closure that takes one argument and returns itself. Lean code may apply
    such a value to any number of arguments, and expects the same value back.
    Calling this function causes the unit to define the closure. *)
val erased : t -> Simple.t

(** Whether the unit has to define the closure of {!erased}. *)
val erased_used : t -> bool

(** The identifiers of the closure of {!erased}. *)
val erased_ids : t -> Lcnf_globals.function_identifiers

(** {1 String literals} *)

(** The symbol of a string literal. The literal is then included in {!strings}.
*)
val string_symbol : t -> string -> Symbol.t

(** The string literals encountered so far, with their symbols. *)
val strings : t -> (string * Symbol.t) list

(** {1 Code} *)

(** Records that the unit defines the code with the given identifier. *)
val record_code : t -> Code_id.t -> unit

(** The offsets of the slots that each function's code allocates. No code
    allocates closures, so each code ID recorded so far maps to empty slot
    offsets. *)
val code_slot_offsets : t -> Slot_offsets.t Code_id.Map.t

(** {1 The runtime} *)

(** Records that the unit refers to the [Lean_runtime] module. *)
val record_runtime_use : t -> unit

(** Whether {!record_runtime_use} was called. *)
val runtime_used : t -> bool

(** {1 Code that cannot be translated} *)

(** Records that the unit contains code that cannot be translated, or a use of a
    function that the runtime lacks, for the given reason. [loc] is the location
    in the Lean source of the declaration that contains the code, if it is
    known. *)
val record_unsupported : t -> loc:Location.t option -> string -> unit

(** The recorded reasons with their locations, in the order in which they were
    first recorded. *)
val unsupported : t -> (Location.t option * string) list

(** Reports the code of the unit that cannot be compiled: each reason recorded
    with {!record_unsupported}, and each declaration for which Lean provided no
    code. The recorded reasons are the constructs that the translator does not
    support, and the uses of a function of Lean's runtime that the OxCaml
    runtime lacks. Such a use is not recorded in a unit of Lean's libraries (see
    {!Lcnf_globals.Missing_extern}), so it is not reported there.

    If [stub_missing_externs] is false, this function raises {!Lcnf_error.Error}
    if there is anything to report. If it is true, as with
    [-lean-stub-missing-externs], each reason and each declaration is reported
    as warning 223 [lean-unsupported], which [-w] and [-warn-error] control. The
    warning for a recorded reason is at the declaration that contains the code,
    if its location is known. The other warnings are at the file. The program
    then fails at run time if it reaches the code concerned. *)
val report_problems : t -> stub_missing_externs:bool -> Lcnf.t -> unit
