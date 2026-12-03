(* Tests of [Stypes] and [Cmt2annot] through their interfaces, in the ways the
   compiler doesn't use them: annotations of calls, dumping to the standard
   output, annotations without a source file, rebuilding environments from their
   summaries, and parts of typed trees that the compiler doesn't save. *)

let section name = Printf.printf "== %s\n%!" name

let () = Clflags.annotations := true

let typecheck src =
  let lexbuf = Lexing.from_string src in
  Location.init lexbuf "test.ml";
  let str = Parse.implementation lexbuf in
  let str, _, _, _, _, _ =
    Typemod.type_structure (Lazy.force Env.initial) str
  in
  str

let pos cnum =
  { Lexing.pos_fname = "test.ml"; pos_lnum = 1; pos_bol = 0; pos_cnum = cnum }

let loc a b = { Location.loc_start = a; loc_end = b; loc_ghost = false }

let () =
  section "calls";
  (* Calls are annotated with their kind; a call at the location of the previous
     annotation doesn't repeat the location. A dummy position is printed as
     [--]. *)
  Stypes.record (An_call (loc (pos 0) (pos 5), Tail));
  Stypes.record (An_call (loc (pos 0) (pos 5), Stack));
  Stypes.record (An_call (loc (pos 6) (pos 9), Inline));
  Stypes.record (An_call (loc Lexing.dummy_pos (pos 10), Tail));
  Stypes.dump None;
  flush stdout

let () =
  section "an implementation without source file, from summaries";
  (* Without a source file, the scope of toplevel definitions ends at an unknown
     position. Environments rebuilt from their summaries give the same
     definitions. *)
  let str = typecheck "let x = 1\nlet y = x" in
  Cmt2annot.gen_annot None ~sourcefile:None ~use_summaries:true
    (Cmt_format.Implementation str);
  flush stdout;
  section "an interface";
  (* Interfaces have no annotations. *)
  (match typecheck "module type S = sig val v : int end" with
  | { str_items =
        [ { str_desc =
              Tstr_modtype
                { mtd_type = Some { mty_desc = Tmty_signature sg; _ }; _ };
            _
          } ];
      _
    } ->
    Cmt2annot.gen_annot None ~sourcefile:None ~use_summaries:false
      (Cmt_format.Interface sg)
  | _ -> print_endline "unexpected typed tree");
  flush stdout

let () =
  section "parts";
  (* Parts are annotated like the structures they come from. *)
  match typecheck "let z = 2" with
  | { str_items = [item]; _ } as str ->
    let iter = Cmt2annot.iterator ~scope:Location.none false in
    Cmt2annot.binary_part iter (Partial_structure_item item);
    Cmt2annot.binary_part iter (Partial_structure str);
    Stypes.dump None;
    flush stdout
  | _ -> print_endline "unexpected typed tree"
