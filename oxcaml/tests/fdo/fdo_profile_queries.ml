(* Unit tests for [Fdo_profile] queries on hand-built profiles. *)

module P = Fdo_profile
module C = Fdo_counter

let function_ name =
  C.Function.create_original (C.Name.create ~name_str:name ~discriminator:0)

let body_hash n = C.Body_hash.of_int32 (Int32.of_int n)

(* [g] is called by [f1] at [c1] (inlined) and by [f2] at [c2] (not inlined). *)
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
      P.Writer.add_body w
        ~entry:(C.Function.entry_position_hash function_)
        body_hash)
    [g, g_body; f1, f1_body; f2, f2_body];
  (* 100 calls of the out-of-line [g] from [c2]. *)
  P.Writer.add w (C.hash entry @ C.hash c2) ~count:100L;
  P.Writer.add w (C.hash branch @ C.hash c2) ~count:100L;
  (* 900 executions of the copy of [g] inlined at [c1]. *)
  P.Writer.add w (C.hash (C.inline entry ~at:c1)) ~count:900L;
  P.Writer.add w (C.hash (C.inline branch ~at:c1)) ~count:900L;
  P.Writer.For_testing.to_profile w

let () =
  let p = profile () in
  (* Without context: the out-of-line [g] and its inlined copy together. *)
  print_bound "entry of g" (P.count p entry);
  print_bound "branch of g" (P.count p branch);
  print_bound "branch of g inlined at c1" (P.count p (C.inline branch ~at:c1));
  (* [g] was called out-of-line at [c2] in the profile, not inlined. *)
  print_bound "branch of g inlined at c2" (P.count p (C.inline branch ~at:c2));
  (* [f1] existed with this body, but call site [c3] was never reached. *)
  print_bound "branch of g inlined at c3"
    (P.count p (C.inline branch ~at:(call f1 f1_body 1)));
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

(* Call target counts depend on the call site's inlining context. Callees
   reached only through another caller of [h] count 0, unless the caller's body
   changed (then their count is unknown). *)
let () =
  let h = function_ "H.h" and h_body = body_hash 0x11 in
  let foo = function_ "M.foo" and bar = function_ "M.bar" in
  let c = call h h_body 0 in
  let w = P.Writer.create () in
  List.iter
    (fun (fn, bh) ->
      P.Writer.add_body w ~entry:(C.Function.entry_position_hash fn) bh)
    [h, h_body; f1, f1_body; f2, f2_body; foo, body_hash 1; bar, body_hash 2];
  P.Writer.add w
    (C.hash (C.function_entry foo) @ C.hash (C.inline c ~at:c1))
    ~count:100L;
  P.Writer.add w
    (C.hash (C.function_entry bar) @ C.hash (C.inline c ~at:c2))
    ~count:500L;
  let p = P.Writer.For_testing.to_profile w in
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
      |> List.map (fun (h, bound) ->
          Format.asprintf "%s: %a" (name h) P.Bound.print bound)
      |> List.sort String.compare |> String.concat ", "
    in
    Printf.printf "%s: [%s]\n" label targets
  in
  show "inlined c at c1" (C.inline c ~at:c1);
  show "inlined c at c2" (C.inline c ~at:c2);
  show "inlined c at edited c1" (C.inline c ~at:(call f1 (body_hash 0xed) 0))

(* Lost-context paths widen bounds and scale estimates for deeper contexts. *)
let () =
  let w = P.Writer.create () in
  P.Writer.add_body w ~entry:(C.Function.entry_position_hash g) g_body;
  P.Writer.add_body w ~entry:(C.Function.entry_position_hash f2) f2_body;
  P.Writer.add w (C.hash branch @ C.hash c2) ~count:30L;
  P.Writer.add w (C.hash branch) ~count:10L;
  let p = P.Writer.For_testing.to_profile w in
  print_bound "branch of g inlined at c2, with lost context"
    (P.count p (C.inline branch ~at:c2));
  print_bound "branch of g, with lost context" (P.count p branch)

let () =
  let p = profile () in
  let status function_ body_hash =
    P.Body_status.to_string (P.body_status p ~function_ ~body_hash)
  in
  Printf.printf "g: %s; g edited: %s; h: %s\n" (status g g_body)
    (status g (body_hash 0xed))
    (status (function_ "H.h") g_body)

let () =
  let file = Filename.temp_file "fdo_profile_queries" ".fdo" in
  let w = P.Writer.create () in
  P.Writer.add w (C.hash branch) ~count:1L;
  P.Writer.write w ~filename:file;
  let contents = In_channel.with_open_bin file In_channel.input_all in
  Out_channel.with_open_bin file (fun oc ->
      Out_channel.output_string oc
        (String.sub contents 0 (String.length contents - 1)));
  (match P.load ~filename:file with
  | (_ : P.t) -> print_endline "truncated profile: loaded"
  | exception P.Error _ -> print_endline "truncated profile: error");
  Sys.remove file
