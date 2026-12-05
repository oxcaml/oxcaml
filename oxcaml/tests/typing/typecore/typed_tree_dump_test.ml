(* Ported from Leo White (AI)'s later unit tests, for code that no other
   test reaches. *)

(* The typed tree of a program, printed with [Printtyped] (its nodes,
   locations, extras, attributes, sorts and modes), followed by the type of
   each expression. The program applies a function with a position argument
   where a function without one is expected, so the type checker eliminates
   that argument by eta expansion, which builds modes that don't show in the
   program's types. *)

open Typedtree

let () =
  Clflags.color := Some Misc.Color.Never;
  (* Without ident stamps. *)
  Clflags.unique_ids := false;
  Language_extension.set_universe_and_enable_all
    Language_extension.Universe.maximal;
  ignore (Warnings.parse_options false "-a");
  ignore Printtyp.type_expr

let parse src =
  let lexbuf = Lexing.from_string src in
  Location.init lexbuf "sample.ml";
  Parse.implementation lexbuf

let print_loc (loc : Location.t) =
  Printf.sprintf "%d:%d-%d:%d%s" loc.loc_start.pos_lnum
    (loc.loc_start.pos_cnum - loc.loc_start.pos_bol)
    loc.loc_end.pos_lnum
    (loc.loc_end.pos_cnum - loc.loc_end.pos_bol)
    (if loc.loc_ghost then " ghost" else "")

(* The type of each expression, in the order of the typed tree. *)
let print_types ppf str =
  let it =
    { Tast_iterator.default_iterator with
      expr =
        (fun self e ->
          Format.fprintf ppf "%s: %a@." (print_loc e.exp_loc) Printtyp.type_expr
            e.exp_type;
          Tast_iterator.default_iterator.expr self e)
    }
  in
  it.structure it str

(* Mode variables print as [modevar#N], where N (in hex) depends on how many
   were made before: number them in order of appearance instead. *)
let renumber_mode_variables s =
  let prefix = "modevar#" in
  let numbers = Hashtbl.create 16 in
  let out = Buffer.create (String.length s) in
  let is_hex c =
    match c with '0' .. '9' | 'a' .. 'f' -> true | _ -> false
  in
  let n = String.length s and p = String.length prefix in
  let rec loop i =
    if i < n
    then
      if i + p <= n && String.sub s i p = prefix
      then (
        let j = ref (i + p) in
        while !j < n && is_hex s.[!j] do
          incr j
        done;
        let id = String.sub s (i + p) (!j - i - p) in
        let k =
          match Hashtbl.find_opt numbers id with
          | Some k -> k
          | None ->
            let k = Hashtbl.length numbers + 1 in
            Hashtbl.add numbers id k;
            k
        in
        Buffer.add_string out (prefix ^ string_of_int k);
        loop !j)
      else (
        Buffer.add_char out s.[i];
        loop (i + 1))
  in
  loop 0;
  Buffer.contents out

let dump name src =
  Printf.printf "== %s\n%s\n%!" name src;
  let str, _, _, _, _, _ =
    Typemod.type_structure (Lazy.force Env.initial) (parse src)
  in
  let output =
    Format.asprintf "%a@.%a" Printtyped.implementation str print_types str
  in
  print_string (renumber_mode_variables output)

let () =
  dump "eliminated position argument"
    "let p ~(pos : [%call_pos]) () = let _ = pos in 0\n\
     let apply (k : unit -> int) = k ()\n\
     let r = apply p"
