(* Queries of FDO profiles ([Fdo_profile]), on profiles written by hand. *)

module P = Fdo_profile
module C = Fdo_counter

let function_ name =
  C.Function.create_original (C.Name.create ~name_str:name ~discriminator:0)

let body_hash n = C.Body_hash.of_int32 (Int32.of_int n)

(* [g] is called by [f1] at [c1], where it is inlined, and by [f2] at [c2],
   where it is not. *)
let g = function_ "G.g"

let f1 = function_ "F.f1"

let f2 = function_ "F.f2"

let g_body = body_hash 0x9

let f1_body = body_hash 0xf1

let f2_body = body_hash 0xf2

let entry = C.function_entry g

let branch =
  C.of_position
    (C.Position.create_branch ~function_:g ~body_hash:g_body ~index:1)

let call function_ body_hash index =
  C.of_position (C.Position.create_call ~function_ ~body_hash ~index)

let c1 = call f1 f1_body 0

let c2 = call f2 f2_body 0

let print_bound name bound = Format.printf "%s: %a@." name P.Bound.print bound

let profile () =
  let w = P.Writer.create () in
  List.iter
    (fun (function_, body_hash) ->
      P.Writer.add_body w (C.Function.entry_position_hash function_) body_hash)
    [g, g_body; f1, f1_body; f2, f2_body];
  (* 100 calls of the out-of-line [g] from [c2]. *)
  P.Writer.add w ~static:(C.hash entry) ~dynamic:(C.hash c2) ~count:100L;
  P.Writer.add w ~static:(C.hash branch) ~dynamic:(C.hash c2) ~count:100L;
  (* 900 executions of the copy of [g] inlined at [c1], whose entry counter is
     dropped. *)
  P.Writer.add w
    ~static:(C.hash (C.inline branch ~at:c1))
    ~dynamic:[] ~count:900L;
  P.Writer.to_profile w

let () =
  let p = profile () in
  print_bound "entry of the out-of-line g" (P.count p entry);
  print_bound "branch of the out-of-line g" (P.count p branch);
  print_bound "branch of g inlined at c1" (P.count p (C.inline branch ~at:c1));
  (* The profiled build made a call at [c2]: its level was dynamic. *)
  print_bound "branch of g inlined at c2" (P.count p (C.inline branch ~at:c2));
  (* [f1] existed, with this body, but its call site [c3] was never reached. *)
  print_bound "branch of g inlined at c3"
    (P.count p (C.inline branch ~at:(call f1 f1_body 1)));
  (* The profiled build did not have this body of [f1]. *)
  print_bound "branch of g inlined at c1 of another body"
    (P.count p (C.inline branch ~at:(call f1 (body_hash 0xed) 0)));
  print_bound "other arm of the branch"
    (P.count p
       (C.of_position
          (C.Position.create_branch ~function_:g ~body_hash:g_body ~index:2)));
  print_bound "branch of another body of g"
    (P.count p
       (C.of_position
          (C.Position.create_branch ~function_:g ~body_hash:(body_hash 0xed)
             ~index:1)));
  Printf.printf "call targets of c2: %d, of c1: %d\n"
    (List.length (P.call_targets p c2))
    (List.length (P.call_targets p c1))

(* Call targets of an inlined call site are filtered by its inlining context:
   callees only reached from another caller of the inlined helper are excluded,
   unless the querying caller's body changed. *)
let () =
  let h = function_ "H.h" and h_body = body_hash 0x11 in
  let foo = function_ "M.foo" and bar = function_ "M.bar" in
  let c = call h h_body 0 in
  let w = P.Writer.create () in
  List.iter
    (fun (fn, bh) -> P.Writer.add_body w (C.Function.entry_position_hash fn) bh)
    [h, h_body; f1, f1_body; f2, f2_body; foo, body_hash 1; bar, body_hash 2];
  P.Writer.add w
    ~static:(C.hash (C.function_entry foo))
    ~dynamic:(C.hash (C.inline c ~at:c1))
    ~count:100L;
  P.Writer.add w
    ~static:(C.hash (C.function_entry bar))
    ~dynamic:(C.hash (C.inline c ~at:c2))
    ~count:500L;
  let p = P.Writer.to_profile w in
  let name hash =
    if C.Position_hash.equal hash (C.Function.entry_position_hash foo)
    then "foo"
    else if C.Position_hash.equal hash (C.Function.entry_position_hash bar)
    then "bar"
    else "?"
  in
  let show label callsite =
    let targets =
      P.call_targets p callsite
      |> List.map (fun (h, n) -> Printf.sprintf "%s:%Ld" (name h) n)
      |> List.sort String.compare |> String.concat ", "
    in
    Printf.printf "%s: [%s]\n" label targets
  in
  show "inlined c at c1" (C.inline c ~at:c1);
  show "inlined c at c2" (C.inline c ~at:c2);
  show "inlined c at edited c1" (C.inline c ~at:(call f1 (body_hash 0xed) 0))

(* Paths without dynamic context may be any copy's: they widen the bounds of the
   copies that the profiled build did not inline, and the estimate splits them
   like the paths that have the context. *)
let () =
  let w = P.Writer.create () in
  P.Writer.add_body w (C.Function.entry_position_hash g) g_body;
  P.Writer.add_body w (C.Function.entry_position_hash f2) f2_body;
  P.Writer.add w ~static:(C.hash branch) ~dynamic:(C.hash c2) ~count:30L;
  P.Writer.add w ~static:(C.hash branch) ~dynamic:[] ~count:10L;
  let p = P.Writer.to_profile w in
  print_bound "branch of g inlined at c2, with lost context"
    (P.count p (C.inline branch ~at:c2));
  print_bound "branch of the out-of-line g, with lost context"
    (P.count p branch)

let () =
  let p = profile () in
  let status function_ body_hash =
    P.Body_status.to_string (P.body_status p ~function_ ~body_hash)
  in
  Printf.printf "g: %s; g edited: %s; h: %s\n" (status g g_body)
    (status g (body_hash 0xed))
    (status (function_ "H.h") g_body)

(* A corrupted profile is reported. *)
let () =
  let file = Filename.temp_file "fdo_profile_queries" ".fdo" in
  let w = P.Writer.create () in
  P.Writer.add_counter w branch ~count:1L;
  P.Writer.write w ~filename:file;
  let contents = In_channel.with_open_bin file In_channel.input_all in
  Out_channel.with_open_bin file (fun oc ->
      Out_channel.output_string oc
        (String.sub contents 0 (String.length contents - 1)));
  (match P.load ~filename:file with
  | (_ : P.t) -> print_endline "truncated profile: loaded"
  | exception P.Error _ -> print_endline "truncated profile: error");
  Sys.remove file
