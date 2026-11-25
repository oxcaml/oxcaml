(* The parts of the metadata format that its encoder and decoder share
   ([Fdo_metadata_format]): each encoding is decoded back to what it encodes. *)

module F = Fdo_metadata_format
module Table = F.Counter_table

let hashes l =
  List.map (fun n -> Fdo_counter.Position_hash.of_int32 (Int32.of_int n)) l

let to_string counter =
  String.concat " <- "
    (List.map
       (fun h -> Printf.sprintf "%lx" (Fdo_counter.Position_hash.to_int32 h))
       counter)

(* Counters innermost first, as in the metadata. *)
let counters =
  [[1]; [2; 1]; [3; 2; 1]; [4; 2; 1]; [4; 2; 1]; [5]; [6; 7; 8]; [1]; [2]]
  |> List.map hashes

let print_node index ({ hash; context } : Table.Node.t) =
  Printf.printf "  %d: %s, context %s\n" index (to_string [hash])
    (match context with
    | None -> "none"
    | Some context -> string_of_int context)

let () =
  print_endline "counter table:";
  let builder = Table.Builder.create () in
  let indexes = List.map (Table.Builder.add builder) counters in
  let nodes = Table.Builder.nodes builder in
  List.iteri print_node nodes;
  match Table.of_nodes nodes with
  | None -> print_endline "  NOT DECODED BACK"
  | Some table ->
    List.iter2
      (fun counter index ->
        Printf.printf "  %s at %d, %s\n" (to_string counter) index
          (match Table.find table index with
          | Some found
            when List.equal Fdo_counter.Position_hash.equal found counter ->
            "decoded back"
          | Some _ | None -> "NOT DECODED BACK"))
      counters indexes;
    Printf.printf "  index past the table: %s\n"
      (match Table.find table (List.length nodes) with
      | Some _ -> "found"
      | None -> "not found")

let () =
  print_endline "invalid tables:";
  let node hash context : Table.Node.t =
    { hash = List.hd (hashes [hash]); context }
  in
  List.iter
    (fun (what, nodes) ->
      Printf.printf "  %s: %s\n" what
        (match Table.of_nodes nodes with
        | Some _ -> "accepted"
        | None -> "rejected"))
    [ "context is the counter itself", [node 1 None; node 2 (Some 1)];
      "context follows the counter", [node 1 (Some 1); node 2 None];
      "context outside the table", [node 1 (Some 5)] ]

let actions : int64 F.Action.t list =
  let c = hashes [1; 2] in
  [ Count_taken c;
    Count_fallthrough c;
    Count_executed c;
    Count_call { return_address = 7L; counter = c };
    Count_tail_call c;
    Count_indirect_jump { target = 9L; counter = c };
    Unwind_to_handler ]

let () =
  print_endline "actions:";
  List.iter
    (fun action ->
      let kind = F.Kind.of_action action in
      let flags = F.Kind.to_flags kind in
      let rebuilt =
        F.Kind.to_action kind ~operand:(F.Action.operand action)
          ~counter:(F.Action.counter action)
      in
      Printf.printf "  flags %02x%s, rebuilt from its parts: %b\n" flags
        (if F.Kind.of_flags flags = Some kind then "" else " NOT DECODED BACK")
        (rebuilt = Some action))
    actions;
  Printf.printf "  valid flags bytes: %d\n"
    (Seq.length
       (Seq.filter
          (fun n -> Option.is_some (F.Kind.of_flags n))
          (Seq.init 256 Fun.id)))
