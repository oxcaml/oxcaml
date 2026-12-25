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

let usage =
  "usage: lean_test missing-externs -runtime CMI -declared FILE -missing FILE\n\
  \         -o REPORT\n\n\
   Compares the functions that Lean's library declares with\n\
   @[extern \"name\"] with the functions that the Lean runtime, whose\n\
   compiled interface is CMI, defines. Lean code that calls a function that\n\
   the runtime lacks does not work, so each such function must be listed in\n\
   the file of -missing. A listed function that the runtime now defines, or\n\
   that Lean no longer declares, is also reported.\n\n\
   The file of -declared has a line \"extern FUNCTION MODULE DECLARATION\"\n\
   for each declaration with a C function, and a line \"export NAME\" for\n\
   each exported declaration. A function under whose name a Lean declaration\n\
   is exported (@[export name]) is defined by that declaration, and is not\n\
   missing. Finding fewer than 500 declared functions is reported too. This\n\
   prevents a change in Lean's attributes from making the check vacuous.\n\
   The exit status is 0 if there is nothing to report.\n\n\
   REPORT lists each function that the runtime lacks, with the module that\n\
   declares it and the declaration."

module String_map = Map.Make (String)
module String_set = Set.Make (String)

let minimum = 500

(* The functions that the file declares, each with the module and the name of
   its declaration, and the names under which declarations are exported. The
   declaration given for a function is the first in the order of the modules and
   of their names. *)
let read_declared file =
  List.fold_left
    (fun (declared, exported) line ->
      match String.split_on_char ' ' line with
      | "extern" :: function_ :: (_ :: _ as declaration) ->
        let declaration = String.concat " " declaration in
        ( String_map.update function_
            (function
              | Some first when String.compare first declaration <= 0 ->
                Some first
              | Some _ | None -> Some declaration)
            declared,
          exported )
      | ["export"; name] -> declared, String_set.add name exported
      | _ -> declared, exported)
    (String_map.empty, String_set.empty)
    (In_channel.with_open_text file In_channel.input_lines)

let run arguments =
  let runtime = ref None in
  let declared = ref None in
  let missing = ref None in
  let output = ref None in
  let files =
    Inputs.options_and_files ~usage
      [ "-runtime", Inputs.set runtime, "CMI The interface of the runtime";
        ( "-declared",
          Inputs.set declared,
          "FILE The functions that Lean's library declares" );
        "-missing", Inputs.set missing, "FILE The functions known to be missing";
        "-o", Inputs.set output, "REPORT The report to write" ]
      arguments
  in
  if not (List.is_empty files) then Inputs.fail "%s" usage;
  let required option = Inputs.required ~usage !option in
  let runtime = Runtime_interface.read (required runtime) in
  let declared, exported = read_declared (required declared) in
  let list_file = required missing in
  let list = Filename.basename list_file in
  let listed = List.map fst (Inputs.listed list_file) in
  let missing =
    String_map.filter
      (fun name _ ->
        (not (Runtime_interface.defines runtime name))
        && not (String_set.mem name exported))
      declared
  in
  Out_channel.with_open_text (required output) (fun out ->
      String_map.iter
        (fun name declaration -> Printf.fprintf out "%s %s\n" name declaration)
        missing);
  let problems = ref [] in
  let report problem = problems := problem :: !problems in
  String_map.iter
    (fun name declaration ->
      if not (List.mem name listed)
      then
        let module_, declaration =
          match String.index_opt declaration ' ' with
          | Some space ->
            ( String.sub declaration 0 space,
              String.sub declaration (space + 1)
                (String.length declaration - space - 1) )
          | None -> declaration, ""
        in
        report
          (Printf.sprintf
             "MISSING %s: declared by %s in %s; implement it, or add it to %s\n"
             name declaration module_ list))
    missing;
  List.iter
    (fun name ->
      if not (String_map.mem name missing)
      then
        let reason =
          if Runtime_interface.defines runtime name
          then "the runtime defines it"
          else if String_set.mem name exported
          then "a Lean declaration is exported under this name"
          else "no module declares it"
        in
        report
          (Printf.sprintf "NOT MISSING %s: %s; remove it from %s\n" name reason
             list))
    (List.sort_uniq String.compare listed);
  let count = String_map.cardinal declared in
  Printf.printf
    "%d functions declared by Lean's library, of which the runtime lacks %d\n"
    count
    (String_map.cardinal missing);
  if count < minimum
  then
    report
      (Printf.sprintf
         "TOO FEW DECLARED: %d functions, fewer than %d; has Lean's extern \
          attribute changed?\n"
         count minimum);
  let problems = List.rev !problems in
  List.iter print_string problems;
  match problems with [] -> () | _ :: _ -> exit 1
