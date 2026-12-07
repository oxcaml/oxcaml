(******************************************************************************
 *                                  OxCaml                                    *
 *                               Jane Street                                  *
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

module Metadata_format = Fdo_metadata_format
module Action = Metadata_format.Action
module Branch = Perf_script.Branch

module Counted = struct
  type t =
    { static : Fdo_counter.Hashed.t;
      dynamic : Fdo_counter.Hashed.t
    }
end

module Trace_event = struct
  type t =
    | Branch of Branch.t
    | Count of Counted.t
    | Call of Fdo_counter.Hashed.t
    | Tail_call of Fdo_counter.Hashed.t
    | Return
    | Unwind_to_handler
    | Skip_call
    | Discard_context
end

module Address_map = Map.Make (Int64)
module Function = Metadata_format.Function

type t =
  { taken : int64 Action.t list Address_map.t;
        (** The actions that apply when the instruction at the address branches,
            in metadata order. *)
    fallthrough : int64 Action.t list Address_map.t;
        (** The actions that apply when the instruction at the address executes
            without branching, in metadata order. *)
    functions : int64 Function.t Address_map.t  (** By start address. *)
  }

let create (metadata : Fdo_metadata_decode.t) =
  let add address action actions =
    Address_map.update address
      (fun at_address -> Some (action :: Option.value at_address ~default:[]))
      actions
  in
  let add_entry (taken, fallthrough)
      ({ address; action } : int64 Metadata_format.Entry.t) =
    ( (if Action.on_taken action then add address action taken else taken),
      if Action.on_fallthrough action
      then add address action fallthrough
      else fallthrough )
  in
  let taken, fallthrough =
    List.concat_map
      (fun (fn : int64 Function.t) -> fn.entries)
      metadata.functions
    |> List.fold_left add_entry (Address_map.empty, Address_map.empty)
  in
  { taken = Address_map.map List.rev taken;
    fallthrough = Address_map.map List.rev fallthrough;
    functions =
      List.to_seq metadata.functions
      |> Seq.map (fun (fn : int64 Function.t) -> fn.start, fn)
      |> Address_map.of_seq
  }

let actions_at actions address =
  Option.value (Address_map.find_opt address actions) ~default:[]

let function_at t address =
  match
    Address_map.find_last_opt
      (fun start -> Int64.compare start address <= 0)
      t.functions
  with
  | Some (_, fn) when Function.contains fn address -> Some fn
  | Some _ | None -> None

let function_start t address =
  Option.map
    (fun ({ start; _ } : int64 Function.t) -> start)
    (function_at t address)

module Frame = struct
  (** A call that led to the current code, which a return pops. *)
  type t =
    { counter : Fdo_counter.Hashed.t;
      return_address : int64 option;  (** [None] for a tail call. *)
      caller : int64 option
          (** The start of the machine function of the call, if any. *)
    }

  let context frames = List.concat_map (fun { counter; _ } -> counter) frames

  (* The frames below the first one that satisfies [f], or [None]. *)
  let rec below frames ~f =
    match frames with
    | [] -> None
    | frame :: frames -> if f frame then Some frames else below frames ~f
end

(* The dynamic context, newest frame first. *)
type state = { mutable frames : Frame.t list }

let apply t state ~count ~(trace : Trace_event.t -> unit) ~address
    (action : int64 Action.t) =
  let push counter ~return_address =
    state.frames
      <- { Frame.counter; return_address; caller = function_start t address }
         :: state.frames
  in
  match action with
  | Count_call { return_address; counter } ->
    count counter;
    trace (Call counter);
    push counter ~return_address:(Some return_address)
  | Count_tail_call counter ->
    count counter;
    trace (Tail_call counter);
    push counter ~return_address:None
  | Count_taken counter
  | Count_fallthrough counter
  | Count_executed counter
  | Count_indirect_jump { counter; _ } ->
    count counter
  | Unwind_to_handler ->
    trace Unwind_to_handler;
    let caller = function_start t address in
    state.frames
      <- Frame.below state.frames ~f:(fun (frame : Frame.t) ->
             Option.is_some caller
             && Option.equal Int64.equal frame.caller caller)
         |> Option.value ~default:[]

let return_to state ~(trace : Trace_event.t -> unit) target =
  match
    Frame.below state.frames ~f:(fun (frame : Frame.t) ->
        Option.equal Int64.equal frame.return_address (Some target))
  with
  | Some frames ->
    trace Return;
    state.frames <- frames
  | None -> ()

(* LBR gives instruction boundaries. Recognize a near RET, including legacy and
   REX prefixes, without disassembling the rest of the instruction set. *)
let is_return ~code_byte address =
  let byte offset =
    if offset >= 15
    then None
    else code_byte (Int64.add address (Int64.of_int offset))
  in
  let rec opcode offset =
    match byte offset with
    | Some 0xc3 -> true
    | Some 0xc2 ->
      Option.is_some (byte (offset + 1)) && Option.is_some (byte (offset + 2))
    | Some (0x26 | 0x2e | 0x36 | 0x3e | 0x64 | 0x65 | 0x66 | 0x67 | 0xf2 | 0xf3)
      ->
      opcode (offset + 1)
    | Some prefix when prefix >= 0x40 && prefix <= 0x4f -> opcode (offset + 1)
    | Some _ | None -> false
  in
  opcode 0

(* The fallthrough actions of the code from [lo] up to (not including) [hi],
   which executed sequentially within one function. *)
let range t ~lo ~hi =
  match function_at t lo with
  | Some fn when Int64.compare lo hi <= 0 && Function.contains fn hi ->
    Address_map.to_seq_from lo t.fallthrough
    |> Seq.take_while (fun (address, _) -> Int64.compare address hi < 0)
    |> List.of_seq
  | Some _ | None -> []

(* Iterate through [branches] from old to new, and [apply] the taken actions
   associated with them. *)
let process_sample ?(trace : Trace_event.t -> unit = ignore) t ~code_byte
    ~branches ~f =
  let state = { frames = [] } in
  let count counter =
    let counted : Counted.t =
      { static = counter; dynamic = Frame.context state.frames }
    in
    trace (Count counted);
    f counted
  in
  let discard_context () =
    if not (List.is_empty state.frames) then trace Discard_context;
    state.frames <- []
  in
  let apply_all ~count (address, actions) =
    List.iter (apply t state ~count ~trace ~address) actions
  in
  let branch previous_target ({ source; target } as branch : Branch.t) =
    let count =
      match previous_target with
      | None -> ignore
      | Some lo ->
        (* apply fallthrough actions *)
        List.iter (apply_all ~count) (range t ~lo ~hi:source);
        count
    in
    trace (Branch branch);
    let source_available = Option.is_some (code_byte source) in
    let target_available = Option.is_some (code_byte target) in
    (* don't know where we came from *)
    if not source_available then discard_context ();
    let called =
      List.fold_left
        (fun called (action : int64 Action.t) ->
          let apply () = apply t state ~count ~trace ~address:source action in
          match action with
          | Count_call _ | Count_tail_call _ ->
            if source_available && target_available
            then (
              apply ();
              true)
            else (
              trace Skip_call;
              called)
          | Count_indirect_jump { target = jump_target; _ } ->
            if Int64.equal jump_target target then apply ();
            called
          | Count_taken _ | Count_fallthrough _ | Count_executed _
          | Unwind_to_handler ->
            apply ();
            called)
        false
        (actions_at t.taken source)
    in
    if source_available && is_return ~code_byte source
    then return_to state ~trace target;
    (* An instrumented call can go through a stub of the executable without
       metadata (e.g. caml_applyN). Other ways out of the annotated code lose
       the dynamic context rather than invent it. *)
    if
      (not target_available)
      || (not called)
         && Option.is_some (function_at t source)
         && Option.is_none (function_at t target)
    then discard_context ();
    Some target
  in
  let (_ : int64 option) = List.fold_left branch None (List.rev branches) in
  ()

let trace_printer metadata t ppf =
  let counter = Fdo_metadata_decode.counter_to_string metadata in
  let entry address = Option.bind (function_at t address) Function.entry in
  let place = function
    | Some hash -> Fdo_metadata_decode.name metadata hash
    | None -> "?"
  in
  let in_unannotated_code = ref false in
  fun (event : Trace_event.t) ->
    match event with
    | Branch { source; target } -> (
      match entry source, entry target with
      | None, None ->
        if not !in_unannotated_code
        then Format.fprintf ppf "branches in unannotated code@.";
        in_unannotated_code := true
      | source, target ->
        in_unannotated_code := false;
        Format.fprintf ppf "branch %s -> %s@." (place source) (place target))
    | Count { static; dynamic = [] } ->
      Format.fprintf ppf "  count %s@." (counter static)
    | Count { static; dynamic } ->
      Format.fprintf ppf "  count %s | %s@." (counter static) (counter dynamic)
    | Call c -> Format.fprintf ppf "  call %s@." (counter c)
    | Tail_call c -> Format.fprintf ppf "  tail_call %s@." (counter c)
    | Return -> Format.fprintf ppf "  return@."
    | Unwind_to_handler -> Format.fprintf ppf "  unwind_to_handler@."
    | Skip_call -> Format.fprintf ppf "  skip call to unavailable code@."
    | Discard_context -> Format.fprintf ppf "  discard context@."
