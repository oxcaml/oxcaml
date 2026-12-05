(* The parts of the metadata format that its encoder and decoder share
   ([Fdo_metadata_format]): each encoding is decoded back to what it encodes. *)

module F = Fdo_metadata_format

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

let () =
  print_endline "counter sharing:";
  let (_ : Fdo_counter.Hashed.t) =
    List.fold_left
      (fun previous counter ->
        let ({ drop; push } as sharing : F.Counter_sharing.t) =
          F.Counter_sharing.diff ~previous counter
        in
        Printf.printf "  %s: drop %d, push [%s], %s\n" (to_string counter) drop
          (to_string push)
          (match F.Counter_sharing.apply ~previous sharing with
          | Some decoded
            when List.equal Fdo_counter.Position_hash.equal decoded counter ->
            "decoded back"
          | Some _ | None -> "NOT DECODED BACK");
        counter)
      F.Counter_sharing.initial counters
  in
  Printf.printf "  dropping more than the previous counter has: %s\n"
    (match
       F.Counter_sharing.apply ~previous:(hashes [1])
         { drop = 2; push = hashes [3] }
     with
    | Some _ -> "accepted"
    | None -> "rejected")

let actions : int64 F.Action.t list =
  let c = hashes [1; 2] in
  [ Count_taken c;
    Count_fallthrough c;
    Count_executed c;
    Count_call { return_address = 7L; counter = c };
    Count_tail_call c;
    Count_indirect_jump { target = 9L; counter = c };
    Unwind_to_handler ]

(* Decodes [flags] with the parts of [action], and the parts read in order. *)
let of_flags flags (action : int64 F.Action.t) =
  let reads = ref [] in
  let read what value =
    reads := what :: !reads;
    value
  in
  let operand what () =
    read what
      (match action with
      | Count_call { return_address = a; _ }
      | Count_indirect_jump { target = a; _ } ->
        a
      | Count_taken _ | Count_fallthrough _ | Count_executed _
      | Count_tail_call _ | Unwind_to_handler ->
        0L)
  in
  let counter ~shared =
    read
      (if shared then "shared counter" else "counter")
      (Option.value (F.Action.counter action) ~default:[])
  in
  let decoded =
    F.Action.of_flags flags ~return_address:(operand "return address")
      ~target:(operand "target") ~counter
  in
  decoded, List.rev !reads

let () =
  print_endline "actions:";
  List.iter
    (fun action ->
      List.iter
        (fun shared ->
          let flags = F.Action.to_flags action ~shared in
          let decoded, reads = of_flags flags action in
          Printf.printf "  flags %02x%s, reads [%s]\n" flags
            (if decoded = Some action then "" else " NOT DECODED BACK")
            (String.concat "; " reads))
        (if Option.is_some (F.Action.counter action)
         then [false; true]
         else [false]))
    actions;
  Printf.printf "  valid flags bytes: %d\n"
    (Seq.length
       (Seq.filter
          (fun n -> Option.is_some (fst (of_flags n Unwind_to_handler)))
          (Seq.init 256 Fun.id)))
