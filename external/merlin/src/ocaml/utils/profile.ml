(**************************************************************************)
(*                                                                        *)
(*                                 OCaml                                  *)
(*                                                                        *)
(*                      Pierre Chambart, OCamlPro                         *)
(*                                                                        *)
(*   Copyright 2015 Institut National de Recherche en Informatique et     *)
(*     en Automatique.                                                    *)
(*                                                                        *)
(*   All rights reserved.  This file is distributed under the terms of    *)
(*   the GNU Lesser General Public License version 2.1, with the          *)
(*   special exception on linking described in the file LICENSE.          *)
(*                                                                        *)
(**************************************************************************)

[@@@ocaml.warning "+a-18-40-42-48"]

type file = string

module Int = Misc.Stdlib.Int
module String = Misc.Stdlib.String

module Counters = struct
  type t = int String.Map.t

  let create () = String.Map.empty
  let get name t = String.Map.find_opt name t |> Option.value ~default:0
  let set name count t = String.Map.add name count t
  let incr name t =
    String.Map.update name
      (fun count_opt ->
        let count = Option.value ~default:0 count_opt in
        Some (succ count))
      t
  let is_empty = String.Map.is_empty
  let union = String.Map.union (fun _ count1 count2 -> Some (count1 + count2))
  let to_string t =
    t
    |> String.Map.bindings
    |> List.map (fun (name, count) -> Printf.sprintf "%s = %d" name count)
    |> String.concat "; "
    |> Printf.sprintf "[%s]"
end

module Measure = struct
  type t = {
    time : float;
    allocated_words : float;
    counters : Counters.t;
  }
  let create ?(counters = Counters.create ()) () =
    let minor_words, promoted_words, major_words = Gc.counters () in
    {
      time = Unix.gettimeofday ();
      allocated_words = minor_words +. major_words -. promoted_words;
      counters = counters;
    }
  (* The baseline for the toplevel "other" row: the clock is wall time, so it
     cannot be taken to have started at zero *)
  let initial = create ()
end

module Measure_diff = struct
  let timestamp = let r = ref (-1) in fun () -> incr r; !r
  type t = {
    timestamp : int;
    start : float; (* When the first of the intervals it adds up started *)
    duration : float;
    allocated_words : float;
    counters : Counters.t;
  }
  let zero () = {
    timestamp = timestamp ();
    start = Float.infinity;
    duration = 0.;
    allocated_words = 0.;
    counters = Counters.create ();
  }
  let accumulate t (m1 : Measure.t) (m2 : Measure.t) = {
    timestamp = t.timestamp;
    start = Float.min t.start m1.time;
    duration = t.duration +. (m2.time -. m1.time);
    allocated_words =
      t.allocated_words +. (m2.allocated_words -. m1.allocated_words);
    counters = Counters.union t.counters m2.counters
  }
  let of_diff m1 m2 =
    accumulate (zero ()) m1 m2
end

type hierarchy =
  | E of (string, Measure_diff.t * hierarchy) Hashtbl.t
[@@unboxed]

let create () = E (Hashtbl.create 2)
let hierarchy = ref (create ())
let reset () = hierarchy := create ()

(* Set while a pass is skipped because of its level: its sub-passes are at
   least as detailed, so they are skipped too *)
let skipping = ref false

<<<<<<< HEAD
type _ counting =
  | Counting : Counters.t counting
  | Not_counting : unit counting

type 'a gated = { f : 'c. 'c counting -> 'a * 'c }

let not_counting { f } =
  let result, () = f Not_counting in
  result

let record_call_with_gated_counters ?(accumulate = false) ?(level = 1) name
    gated =
  if !Clflags.profile_level = 0 || !skipping then
    not_counting gated
  else if !Clflags.profile_level < level then
    Misc.protect_refs [R (skipping, true)] (fun () -> not_counting gated)
||||||| parent of 86c2c6eb66c (Add profiling data to action trace (#8616))
let record_call_internal ?(accumulate = false) ?(level = 1) ?counter_f name f =
  if !Clflags.profile_level = 0 || !skipping then
    f ()
  else if !Clflags.profile_level < level then
    Misc.protect_refs [R (skipping, true)] f
=======
let record_call_internal ?(accumulate = false) ?(level = 1) ?counter_f name f =
  if Clflags.profile_level () = 0 || !skipping then
    f ()
  else if Clflags.profile_level () < level then
    Misc.protect_refs [R (skipping, true)] f
>>>>>>> 86c2c6eb66c (Add profiling data to action trace (#8616))
  else
  let E prev_hierarchy = !hierarchy in
  let start_measure = Measure.create () in
  let this_measure_diff, this_table =
    (* We allow the recording of multiple categories by the same name, for tools
       like ocamldoc that use the compiler libs but don't care about profile
       information, and so may record, say, "parsing" multiple times. *)
    if accumulate
    then
      match Hashtbl.find prev_hierarchy name with
      | exception Not_found -> Measure_diff.zero (), Hashtbl.create 2
      | measure_diff, E table ->
        Hashtbl.remove prev_hierarchy name;
        measure_diff, table
    else Measure_diff.zero (), Hashtbl.create 2
  in
  hierarchy := E this_table;
  let counters = ref (Counters.create ()) in
<<<<<<< HEAD
  Misc.try_finally (fun () ->
      if List.mem `Counters !Clflags.profile_columns then begin
        let result, result_counters = gated.f Counting in
        counters := result_counters;
        result
      end else
        not_counting gated)
||||||| parent of 86c2c6eb66c (Add profiling data to action trace (#8616))
  Misc.try_finally (
    match counter_f with
    | Some counter_f ->
        fun () ->
          let result = f () in
          if List.mem `Counters !Clflags.profile_columns then
            counters := counter_f result;
          result
    | None -> f
    )
=======
  Misc.try_finally (
    match counter_f with
    | Some counter_f ->
        fun () ->
          let result = f () in
          if List.mem `Counters (Clflags.profile_columns ()) then
            counters := counter_f result;
          result
    | None -> f
    )
>>>>>>> 86c2c6eb66c (Add profiling data to action trace (#8616))
    ~always:(fun () ->
        hierarchy := E prev_hierarchy;
        let end_measure = Measure.create ~counters:(!counters) () in
        let measure_diff =
          Measure_diff.accumulate this_measure_diff start_measure end_measure in
        Hashtbl.add prev_hierarchy name (measure_diff, E this_table))

let record_call_with_counters ?accumulate ?level ~counter_f name f =
  record_call_with_gated_counters ?accumulate ?level name
    { f = fun (type c) (counting : c counting) : (_ * c) ->
        let result = f () in
        match counting with
        | Counting -> result, (counter_f result : Counters.t)
        | Not_counting -> result, () }

let record_call ?accumulate ?level name f =
  record_call_with_counters ?accumulate ?level name f
    ~counter_f:(fun _ -> Counters.create ())

let record ?accumulate ?level pass f x =
  record_call ?accumulate ?level pass (fun () -> f x)

let record_with_counters ?accumulate ?level ~counter_f pass f x =
  record_call_with_counters ?accumulate ?level ~counter_f pass (fun () -> f x)

let file_prefix = "file="

(* [annotate_file_name] is imported from the compiler and unused in merlin.
   We comment it out because it refers to an flag unknown to merlin,
   [Clflags.directory].

let annotate_file_name name =
  let file_path = Clflags.prepend_directory name in
  file_prefix ^ file_path
*)

type display = {
  to_string : max:float -> width:int -> string;
  worth_displaying : max:float -> bool;
}

let time_display precision v : display =
  (* Because indentation is meaningful, and because the durations are
     the first element of each row, we can't pad them with spaces. *)
  let to_string_without_unit v ~width = Printf.sprintf "%0*.*f" width precision v in
  let to_string ~max:_ ~width =
    to_string_without_unit v ~width:(width - 1) ^ "s" in
  let worth_displaying ~max:_ =
    float_of_string (to_string_without_unit v ~width:0) <> 0. in
  { to_string; worth_displaying }

let memory_word_display =
  (* To make memory numbers easily comparable across rows, we choose a single
     scale for an entire column. To keep the display compact and not overly
     precise (no one cares about the exact number of bytes), we pick the largest
     scale we can and we only show 3 digits. Avoiding showing tiny numbers also
     allows us to avoid displaying passes that barely allocate compared to the
     rest of the compiler.  *)
  let bytes_of_words words = words *. float_of_int (Sys.word_size / 8) in
  let to_string_without_unit v ~width scale =
    let precision = 3 and precision_power = 1e3 in
    let v_rescaled = bytes_of_words v /. scale in
    let v_rounded =
      floor (v_rescaled *. precision_power +. 0.5) /. precision_power in
    let v_str = Printf.sprintf "%.*f" precision v_rounded in
    let index_of_dot = String.index v_str '.' in
    let v_str_truncated =
      String.sub v_str 0
        (if index_of_dot >= precision
         then index_of_dot
         else precision + 1)
    in
    Printf.sprintf "%*s" width v_str_truncated
  in
  let choose_memory_scale =
    let units = [|"B"; "kB"; "MB"; "GB"|] in
    fun words ->
      let bytes = bytes_of_words words in
      let scale = ref (Array.length units - 1) in
      while !scale > 0 && bytes < 1024. ** float_of_int !scale do
        decr scale
      done;
      1024. ** float_of_int !scale, units.(!scale)
  in
  fun v : display ->
    let to_string ~max ~width =
      let scale, scale_str = choose_memory_scale max in
      let width = width - String.length scale_str in
      to_string_without_unit v ~width scale ^ scale_str
    in
    let worth_displaying ~max =
      let scale, _ = choose_memory_scale max in
      float_of_string (to_string_without_unit v ~width:0 scale) <> 0.
    in
    { to_string; worth_displaying }

let counters_display counters  =
  let to_string ~max:_ ~width:_ = Counters.to_string counters in
  let worth_displaying ~max:_ = not (Counters.is_empty counters) in
  0., { to_string; worth_displaying }

let profile_list (E table) =
  let l = Hashtbl.fold (fun k d l -> (k, d) :: l) table [] in
  List.sort (fun (_, (p1, _)) (_, (p2, _)) ->
    compare p1.Measure_diff.timestamp p2.Measure_diff.timestamp) l

let compute_other_category (E table : hierarchy) (total : Measure_diff.t) =
  let r = ref total in
  Hashtbl.iter (fun _pass ((p2 : Measure_diff.t), _) ->
    let p1 = !r in
    r := {
      timestamp = p1.timestamp;
      start = p1.start;
      duration = p1.duration -. p2.duration;
      allocated_words = p1.allocated_words -. p2.allocated_words;
      counters = Counters.create ();
    }
  ) table;
  !r

type row =
  | R of {
      name : string;
      measure_diff : Measure_diff.t;
      cells : (float * display) list;
      children : row list;
    }

let rec rows_of_hierarchy ~nesting make_row name measure_diff hierarchy =
  let nesting = succ nesting in
  let children =
    rows_of_hierarchy_list ~nesting make_row hierarchy measure_diff
  in
  R { name; measure_diff; cells = make_row measure_diff; children }

and rows_of_hierarchy_list ~nesting make_row hierarchy total =
  let list = profile_list hierarchy in
  let list =
    if list <> [] || nesting = 0
    then list @ [ "other", (compute_other_category hierarchy total, create ()) ]
    else []
  in
  List.map (fun (name, (measure_diff, hierarchy)) ->
    rows_of_hierarchy ~nesting make_row name measure_diff hierarchy
  ) list

let rows_of_hierarchy hierarchy measure_diff columns timings_precision =
  let make_row (p : Measure_diff.t) =
    let make value ~f = value, f value in
    List.map (function
      | `Time ->
        make p.duration ~f:(time_display timings_precision)
      | `Alloc ->
        make p.allocated_words ~f:memory_word_display
      | `Counters -> counters_display p.counters
    ) columns
  in
  rows_of_hierarchy_list ~nesting:0 make_row hierarchy measure_diff

let max_by_column ~n_columns rows =
  let a = Array.make n_columns 0. in
  let rec loop (R { cells; children; _ }) =
    List.iteri (fun i (v, _) -> a.(i) <- Float.max a.(i) v) cells;
    List.iter loop children
  in
  List.iter loop rows;
  a

let width_by_column ~n_columns ~display_cell rows =
  let a = Array.make n_columns 1 in
  let rec loop (R { cells; children; _ }) =
    List.iteri (fun i cell ->
      let _, str = display_cell i cell ~width:0 in
      a.(i) <- Int.max a.(i) (String.length str)
    ) cells;
    List.iter loop children;
  in
  List.iter loop rows;
  a

let output_rows
    ~(output_row : prefix:string -> cell_strings:string list -> name:string -> unit)
    ~(new_prefix : prev:string -> curr_name:string -> string)
    ~(always_output_ancestors : bool)
    ~(pad_empty : bool)
    rows
  =
  let n_columns =
    match rows with
    | [] -> 0
    | R { cells; _ } :: _ -> List.length cells
  in
  let maxs = max_by_column ~n_columns rows in
  let display_cell i (_, c) ~width =
    let display_cell = c.worth_displaying ~max:maxs.(i) in
    display_cell, if display_cell
                  then c.to_string ~max:maxs.(i) ~width
                  else if pad_empty then String.make width '-' else ""
  in
  let widths = width_by_column ~n_columns ~display_cell rows in
  (* We track print row functions in a queue to ensure ancestors not worth displaying have
  print functions executed if a descendant is worth displaying (possible with counters) *)
  let rec loop (R { name; cells; children; _ }) ~prefix ~output_stack =
    let worth_displaying, cell_strings =
      cells
      |> List.mapi (fun i cell -> display_cell i cell ~width:widths.(i))
      |> List.split
    in
    let should_output_row = List.exists (fun b -> b) worth_displaying in
    let output_current () =
      let cell_strings = if should_output_row then cell_strings else [] in
      output_row ~prefix ~cell_strings ~name
    in
    output_stack := output_current :: (if always_output_ancestors then !output_stack else []);
    if should_output_row then
      (List.rev !output_stack |> List.iter (fun f -> f ()); output_stack := []);
    List.iter
      (loop ~prefix:(new_prefix ~prev:prefix ~curr_name:name) ~output_stack)
      children;
    if !output_stack <> [] then output_stack := List.tl !output_stack
  in
  List.iter (loop ~prefix:"" ~output_stack:(ref [])) rows

let output_columns output_rows_f columns ~timings_precision =
  match columns with
  | [] -> ()
  | _ :: _ ->
     let total = Measure_diff.of_diff Measure.initial (Measure.create ()) in
     rows_of_hierarchy !hierarchy total columns timings_precision
     |> output_rows_f

let print ppf =
  output_rows
    ~output_row:(fun ~prefix ~cell_strings ~name ->
      Format.fprintf ppf "%s%s %s@\n" prefix (String.concat " " cell_strings) name)
    ~new_prefix:(fun ~prev ~curr_name:_ -> "  " ^ prev)
    ~always_output_ancestors:true
    ~pad_empty:true
  |> output_columns

let output_to_action_trace columns =
  let nanoseconds seconds = Float.to_int (seconds *. 1e9) in
  let rec write_row ~ancestry_stack
      (R { name; measure_diff = p; children; _ }) =
    let ancestry_stack = name :: ancestry_stack in
    let args =
      [ ("name", Json.String name)
      ; ( "path",
          Json.Array
            (List.rev_map (fun name -> Json.String name) ancestry_stack) )
      ]
    in
    let counters =
      match List.mem `Alloc columns with
      | true ->
        Counters.set "allocated_words" (Float.to_int p.allocated_words)
          p.counters
      | false -> p.counters
    in
    let counters =
      if Counters.is_empty counters then None
      else Some (String.Map.bindings counters)
    in
    Action_trace.write_span ~args ?counters ~name
      ~start_in_nanoseconds:(nanoseconds p.start)
      ~finish_in_nanoseconds:(nanoseconds (p.start +. Float.max 0. p.duration))
      ();
    List.iter (write_row ~ancestry_stack) children
  in
  (* Every row is written, so [timings_precision] is irrelevant. *)
  output_columns (List.iter (write_row ~ancestry_stack:[])) columns
    ~timings_precision:Clflags.default_timings_precision

let column_mapping = [
  `Time, "time";
  `Alloc, "alloc";
  `Counters, "counters"
]

let output_to_csv ppf columns =
  let sanitise_for_csv =
    String.map (fun c -> if Char.equal c ',' then '_' else c) in
  let to_csv cell_strings =
    cell_strings |> List.map sanitise_for_csv |> String.concat ","
  in
  let string_columns = List.map (fun col -> List.assoc col column_mapping) columns in
  if columns <> [] then
    Format.fprintf ppf "%s@\n" (to_csv ("pass name" :: string_columns));
  let add_suffix pass =
    let suffix = if String.starts_with ~prefix:file_prefix pass then "/" else "" in
    pass ^ suffix
  in
  let output_row_f =
    output_rows
      ~output_row:(fun ~prefix ~cell_strings ~name ->
        Format.fprintf ppf "%s@\n" (to_csv ((prefix ^ add_suffix name) :: cell_strings)))
      ~new_prefix:(fun ~prev ~curr_name ->
        Format.sprintf "%s%s/" prev (add_suffix curr_name))
      ~always_output_ancestors:false ~pad_empty:false
  in
  output_columns output_row_f columns

let all_columns = Clflags.all_profile_columns
let column_names = List.map snd column_mapping

let options_doc =
  Printf.sprintf
    " Print performance information for each pass\
   \n    The columns are: %s."
    (String.concat " " column_names)

let generate = "generate"
let transl = "transl"
let typing = "typing"
