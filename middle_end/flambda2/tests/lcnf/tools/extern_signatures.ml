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

(* Checks each function of the Lean runtime against the Lean declarations that
   name it ([@[extern "lean_..."]]), which the compiler trusts. The check covers
   the number of arguments and the representation of each argument and of the
   result.

   The compiler passes to a function of the runtime the parameters that are
   neither erased nor void, or a unit value if there are none. It passes
   [UInt8], [UInt16] and [UInt32], hence [Bool] and [Char], as [int#], [UInt64]
   as [int64#], [USize] as [nativeint#], [Float] as [float#], [Float32] as
   [float32#], and anything else as a value. The result is represented in the
   same way. *)

let usage =
  "usage: lean_test extern-signatures -runtime CMI -known-mismatches FILE\n\
  \         -unchecked FILE [-minimum COUNT] LCNF...\n\n\
   Checks each function of the Lean runtime, whose compiled interface is CMI,\n\
   against the Lean declarations that name it in the LCNF files. LCNF is a\n\
   file, or a directory of files. The check covers the number of arguments\n\
   and the representation of each argument and of the result.\n\n\
   The file of -known-mismatches lists the functions that are known not to\n\
   match, each with a diagnosis. They are reported separately, and a known\n\
   mismatch that no longer occurs is also reported. Every function of the\n\
   runtime that Lean code can name must be checked, unless the file of\n\
   -unchecked lists it. A function that is checked must not be listed there.\n\
   Checking fewer than COUNT functions (by default 500) is also reported.\n\
   This prevents a change in the format of the LCNF files or of the\n\
   interface from making the check vacuous. The exit status is 0 if there is\n\
   nothing to report apart from the known mismatches."

module String_set = Set.Make (String)

let lean_representation (ty : Lcnf.ty) =
  match ty with
  | Uint8 | Uint16 | Uint32 -> "int#"
  | Uint64 -> "int64#"
  | Usize -> "nativeint#"
  | Float -> "float#"
  | Float32 -> "float32#"
  | Object | Tobject | Tagged | Erased | Void -> Runtime_interface.value

(* How the compiler calls the function that a declaration names: the
   representations of the arguments, then that of the result. *)
let call (decl : Lcnf.decl) =
  let passed =
    List.filter_map
      (fun (param : Lcnf.binder) ->
        match param.ty with
        | Erased | Void -> None
        | Object | Tobject | Tagged | Uint8 | Uint16 | Uint32 | Uint64 | Usize
        | Float | Float32 ->
          Some (lean_representation param.ty))
      decl.params
  in
  let arguments =
    match passed with [] -> [Runtime_interface.value] | _ :: _ -> passed
  in
  arguments @ [lean_representation decl.result]

let arrows = String.concat " -> "

let run arguments =
  let runtime = ref None in
  let known_mismatches = ref None in
  let unchecked = ref None in
  let minimum = ref 500 in
  let set_minimum count =
    if count < 0
    then raise (Arg.Bad "the minimum must be a natural number")
    else minimum := count
  in
  let arguments =
    Inputs.options_and_files ~usage
      [ "-runtime", Inputs.set runtime, "CMI The interface of the runtime";
        ( "-known-mismatches",
          Inputs.set known_mismatches,
          "FILE The functions known not to match" );
        ( "-unchecked",
          Inputs.set unchecked,
          "FILE The functions that are not checked" );
        ( "-minimum",
          Arg.Int set_minimum,
          "COUNT The least number of functions to check" ) ]
      arguments
  in
  let files = Inputs.lcnf_files arguments in
  let required option = Inputs.required ~usage !option in
  let runtime = Runtime_interface.read (required runtime) in
  let known = Inputs.listed (required known_mismatches) in
  let unchecked_file = required unchecked in
  let unchecked = Inputs.listed unchecked_file in
  (* The calls seen, each as the name of the function and the representations of
     its arguments and result. *)
  let seen = Hashtbl.create 1024 in
  let checked = ref String_set.empty in
  let mismatched = ref String_set.empty in
  let known_problems = ref [] in
  let problems = ref [] in
  let report problem = problems := problem :: !problems in
  List.iter
    (fun file ->
      List.iter
        (fun (decl : Lcnf.decl) ->
          match decl.body with
          | Extern { c_name; lean_library = _ } -> (
            match Runtime_interface.representations runtime c_name with
            | None -> ()
            | Some oxcaml ->
              let lean = call decl in
              if not (Hashtbl.mem seen (c_name, lean))
              then (
                Hashtbl.add seen (c_name, lean) ();
                checked := String_set.add c_name !checked;
                if not (List.equal String.equal oxcaml lean)
                then (
                  mismatched := String_set.add c_name !mismatched;
                  let problem =
                    Printf.sprintf
                      "%s: extern %s (%s)\n\
                      \  is called as\n\
                      \    %s\n\
                      \  the runtime has\n\
                      \    %s\n"
                      file
                      (Lcnf.Name.display decl.name)
                      c_name (arrows lean)
                      (Runtime_interface.printed_type runtime c_name)
                  in
                  match List.assoc_opt c_name known with
                  | Some diagnosis ->
                    known_problems
                      := Printf.sprintf "KNOWN MISMATCH %s  (%s)\n" problem
                           diagnosis
                         :: !known_problems
                  | None -> report ("MISMATCH " ^ problem))))
          | Code _ | Once _ | Init _ | Import _ | Extern_unsupported _ -> ())
        (Inputs.read_unit file).decls)
    files;
  List.iter
    (fun (c_name, diagnosis) ->
      if
        String_set.mem c_name !checked
        && not (String_set.mem c_name !mismatched)
      then
        report
          (Printf.sprintf "UNEXPECTED MATCH %s (known mismatch: %s)\n" c_name
             diagnosis))
    known;
  let list = Filename.basename unchecked_file in
  List.iter
    (fun c_name ->
      match String_set.mem c_name !checked, List.assoc_opt c_name unchecked with
      | true, Some reason ->
        report
          (Printf.sprintf "CHECKED %s, listed in %s (%s)\n" c_name list reason)
      | false, None ->
        report
          (Printf.sprintf
             "NOT CHECKED %s: no LCNF file declares it, and it is not listed \
              in %s\n"
             c_name list)
      | true, None | false, Some _ -> ())
    (Runtime_interface.functions_for_lean runtime);
  let functions = String_set.cardinal !checked in
  if functions < !minimum
  then
    report
      (Printf.sprintf
         "TOO FEW CHECKED: %d functions, fewer than %d; has the format of the \
          LCNF files or of the interface changed?\n"
         functions !minimum);
  List.iter print_string (List.rev !known_problems);
  Printf.printf "%d signatures of %d functions of the runtime checked\n"
    (Hashtbl.length seen) functions;
  let problems = List.sort String.compare !problems in
  List.iter print_string problems;
  match problems with [] -> () | _ :: _ -> exit 1
