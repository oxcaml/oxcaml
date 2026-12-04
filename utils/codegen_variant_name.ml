(******************************************************************************
 *                                  OxCaml                                    *
 *                        Jacob Van Buren, Jane Street                        *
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

(* This module must stay dependency-free (it may not refer to [Clflags],
   [Config], [Misc] or any other compiler module): it is shared by file copy
   with build tools that cannot link compilerlibs (stdlib/dune_rules/gen.ml,
   ocamltest; see also otherlibs/dynlink/dune).

   Token reservation rule: a token name never contains '-' or '_', and never
   equals a runtime-variant suffix string ("d", "i", "pic", "nnp"), so that
   the runtime-archive name composition in asmcomp/asmlink.ml (runtime_lib)
   and stdlib/dune_rules/gen.ml stays injective.  The consistency test
   (testsuite/tests/frame-pointers/codegen_variant_names.ml) checks the rule
   for every installed variant. *)

type token =
  | Address_sanitizer
  | Frame_pointers
  | Poll_insertion
  | Stack_checks

(* In canonical (sorted-name) order. *)
let all_tokens =
  [Address_sanitizer; Frame_pointers; Poll_insertion; Stack_checks]

let token_name = function
  | Address_sanitizer -> "asan"
  | Frame_pointers -> "fp"
  | Poll_insertion -> "poll"
  | Stack_checks -> "sc"

let token_of_name = function
  | "asan" -> Some Address_sanitizer
  | "fp" -> Some Frame_pointers
  | "poll" -> Some Poll_insertion
  | "sc" -> Some Stack_checks
  | _ -> None

let equal_token t1 t2 =
  match t1, t2 with
  | Address_sanitizer, Address_sanitizer -> true
  | Frame_pointers, Frame_pointers -> true
  | Poll_insertion, Poll_insertion -> true
  | Stack_checks, Stack_checks -> true
  | (Address_sanitizer | Frame_pointers | Poll_insertion | Stack_checks), _ ->
    false

let compare_token t1 t2 = String.compare (token_name t1) (token_name t2)

(* Per-token data tables: the single source of the name/flag scheme: the
   rules of the runtime archives and of the stdlib trees are generated
   from them (stdlib/dune_rules/gen.ml).  The tables in
   Makefile.codegen-variants are a second encoder of the OCAMLPARAM keys
   and of the C flags, and must stay in sync.  What catches drift: the
   consistency test keeps the NAMES honest; OCAMLPARAM drift is a
   fingerprint mismatch when the variant trees are built; the stubs of
   the variant contexts check their C flags (otherlibs/unix). *)

let ocamlopt_flag token ~enabled =
  match token, enabled with
  | Address_sanitizer, true -> "-asan"
  | Address_sanitizer, false -> "-no-asan"
  | Frame_pointers, true -> "-frame-pointers"
  | Frame_pointers, false -> "-no-frame-pointers"
  | Poll_insertion, true -> "-enable-poll-insertion"
  | Poll_insertion, false -> "-disable-poll-insertion"
  | Stack_checks, true -> "-stack-checks"
  | Stack_checks, false -> "-no-stack-checks"

let ocamlparam token ~enabled =
  let value = if enabled then "1" else "0" in
  match token with
  | Address_sanitizer -> "asan=" ^ value
  | Frame_pointers -> "frame-pointers=" ^ value
  | Poll_insertion -> "poll-insertion=" ^ value
  | Stack_checks -> "stack-checks=" ^ value

(* Passed by every C or assembler compilation that states its codegen
   variant on the command line; the headers of a variant's tree then leave
   the axis macros to the command line (see runtime/caml/m.h.in). *)
let explicit_variant_flag = "-DCAML_CODEGEN_VARIANT_EXPLICIT"

(* The flags of a token are those that turn its axis on: an axis is off
   when nothing is said, in the macros (with [explicit_variant_flag] on
   the command line no header defines one) and in the code that the C
   compiler generates (the configured flags turn no axis on).

   The cc/aspp macro flags define the axis macro (-D<macro>=1).  The asan
   -D rides along even though no .S file tests the macro today (same
   safety margin as the fp precedent). *)
let cc_macro_flags = function
  | Address_sanitizer -> ["-DWITH_ADDRESS_SANITIZER=1"]
  | Frame_pointers -> ["-DWITH_FRAME_POINTERS=1"]
  | Stack_checks -> ["-DSTACK_CHECKS_ENABLED=1"]
  | Poll_insertion -> []

let cc_behavioral_flags = function
  | Address_sanitizer -> ["-fsanitize=address"; "-fsanitize-recover=address"]
  | Frame_pointers -> ["-fno-omit-frame-pointer"; "-g"]
  | Poll_insertion | Stack_checks -> []

let cc_flags token = cc_macro_flags token @ cc_behavioral_flags token

let aspp_flags = cc_macro_flags

(* Whether the token changes the runtime (so its archives differ); tokens
   that only affect OCaml code generation share the projection's archives.
   Poll insertion is such a token: inserted polls reuse the ordinary
   caml_call_gc machinery present in every runtime build, so the poll
   variant links the archives of its projection onto the runtime axes, and
   the runtime learns the setting from the program that it starts (see
   [poll_insertion_guard_symbol]). *)
let is_runtime_axis = function
  | Address_sanitizer -> true
  | Frame_pointers -> true
  | Poll_insertion -> false
  | Stack_checks -> true

type t = token list

let base = []

let of_tokens tokens = List.sort_uniq compare_token tokens

let tokens t = t

let mem token t = List.exists (equal_token token) t

let equal t1 t2 = List.equal equal_token t1 t2

let base_name = "base"

let to_string = function
  | [] -> base_name
  | tokens -> String.concat "-" (List.map token_name tokens)

(* Only the canonical form is accepted: known tokens, strictly sorted,
   '-'-joined; the all-off variant is spelled "base", never "". *)
let of_string s =
  if String.equal s base_name
  then Some []
  else
    let rec parse acc = function
      | [] -> Some (List.rev acc)
      | part :: rest -> (
        match token_of_name part with
        | None -> None
        | Some token -> (
          match acc with
          | prev :: _ when compare_token prev token >= 0 -> None
          | _ -> parse (token :: acc) rest))
    in
    parse [] (String.split_on_char '-' s)

let runtime_projection t = List.filter is_runtime_axis t

(* The name of [t]'s runtime projection, spelled as part of an identifier. *)
let runtime_projection_identifier t =
  String.map
    (fun c -> if c = '-' then '_' else c)
    (to_string (runtime_projection t))

let runtime_archive_suffix t =
  match runtime_projection t with
  | [] -> ""
  | _ :: _ -> "_" ^ runtime_projection_identifier t

(* runtime/caml/m.h.in spells the same names, for the runtime that defines
   these symbols: keep the two in step. *)
let runtime_guard_symbol t =
  "caml_runtime_codegen_variant_is_" ^ runtime_projection_identifier t

(* The runtime is the same with and without poll insertion, so the symbol
   of the setting is not the runtime's to define: the startup file of a
   program or of a plugin defines the one of the setting that it is linked
   for (asmcomp/asmgen.ml). *)
let poll_insertion_guard_symbol t =
  if mem Poll_insertion t
  then "caml_poll_insertion_is_enabled"
  else "caml_poll_insertion_is_disabled"

let ocamlopt_flags t =
  List.map (fun token -> ocamlopt_flag token ~enabled:(mem token t)) all_tokens

let ocamlparams t =
  List.map (fun token -> ocamlparam token ~enabled:(mem token t)) all_tokens

let variant_cc_flags t = explicit_variant_flag :: List.concat_map cc_flags t

let variant_aspp_flags t =
  explicit_variant_flag :: List.concat_map aspp_flags t
