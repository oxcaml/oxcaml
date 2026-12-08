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

(* CR-someday yusumez: consider emitting this metadata as an FDO-only DWARF
   compilation unit in .debug_info instead, with vendor tags and attributes, the
   innermost position of each stack inline and the rest as references to a trie
   of inlining contexts. Standard DWARF tools could then read it, and new
   attributes would not break older decoders. *)

let section_name = ".debug_fdo_metadata"

let magic = "FDOM"

let version = 21

(* CR-someday yusumez: Under recursion, the activation that catches an exception
   can be an outer one rather than the one of the nearest frame that
   [Unwind_to_handler] unwinds to. The decoder then keeps the context of the
   inner activation, which is wrong rather than lost. LBR records no stack
   pointer that would tell them apart. *)

module Action = struct
  type 'address t =
    | Count_taken of Fdo_counter.Hashed.t
    | Count_fallthrough of Fdo_counter.Hashed.t
    | Count_executed of Fdo_counter.Hashed.t
    | Count_call of
        { return_address : 'address;
          counter : Fdo_counter.Hashed.t
        }
    | Count_tail_call of Fdo_counter.Hashed.t
    | Count_indirect_jump of
        { target : 'address;
          counter : Fdo_counter.Hashed.t
        }
    | Unwind_to_handler

  let counter = function
    | Count_taken counter
    | Count_fallthrough counter
    | Count_executed counter
    | Count_tail_call counter
    | Count_call { counter; _ }
    | Count_indirect_jump { counter; _ } ->
      Some counter
    | Unwind_to_handler -> None

  let on_taken = function
    | Count_taken _ | Count_executed _ | Count_call _ | Count_tail_call _
    | Count_indirect_jump _ | Unwind_to_handler ->
      true
    | Count_fallthrough _ -> false

  let on_fallthrough = function
    | Count_fallthrough _ | Count_executed _ | Unwind_to_handler -> true
    | Count_taken _ | Count_call _ | Count_tail_call _ | Count_indirect_jump _
      ->
      false

  let shared_bit = 8

  let to_flags t ~shared =
    let code =
      match t with
      | Count_taken _ -> 0
      | Count_fallthrough _ -> 1
      | Count_executed _ -> 2
      | Count_call _ -> 3
      | Count_tail_call _ -> 4
      | Count_indirect_jump _ -> 5
      | Unwind_to_handler -> 6
    in
    code lor if shared then shared_bit else 0

  (* The [let]s read the operand before the counter, an order that record fields
     would not fix. *)
  let of_flags flags ~return_address ~target ~counter =
    let shared = flags land shared_bit <> 0 in
    let counter () = counter ~shared in
    match flags land lnot shared_bit with
    | 0 -> Some (Count_taken (counter ()))
    | 1 -> Some (Count_fallthrough (counter ()))
    | 2 -> Some (Count_executed (counter ()))
    | 3 ->
      let return_address = return_address () in
      let counter = counter () in
      Some (Count_call { return_address; counter })
    | 4 -> Some (Count_tail_call (counter ()))
    | 5 ->
      let target = target () in
      let counter = counter () in
      Some (Count_indirect_jump { target; counter })
    | 6 when not shared -> Some Unwind_to_handler
    | _ -> None
end

module Entry = struct
  type 'address t =
    { address : 'address;
      action : 'address Action.t
    }
end

module Function = struct
  type 'address t =
    { start : 'address;
      finish : 'address;
      entries : 'address Entry.t list
    }

  let entry { entries; _ } =
    List.find_map
      (fun ({ action; _ } : _ Entry.t) ->
        match action with
        | Count_executed [hash]
          when Fdo_counter.Position_hash.is_function_entry hash ->
          Some hash
        | Count_executed _ | Count_taken _ | Count_fallthrough _ | Count_call _
        | Count_tail_call _ | Count_indirect_jump _ | Unwind_to_handler ->
          None)
      entries

  let contains { start; finish; _ } address =
    Int64.compare start address <= 0 && Int64.compare address finish < 0
end

type 'address t =
  { functions : 'address Function.t list;
    body_hashes : Fdo_counter.Body_hash.t Fdo_counter.Position_hash.Tbl.t;
    names : string Fdo_counter.Position_hash.Tbl.t;
    dropped : (Fdo_dropped_counters.Reason.t * Fdo_counter.Hashed.t) list
  }

module Counter_sharing = struct
  type t =
    { drop : int;
      push : Fdo_counter.Hashed.t
    }

  let initial = []

  let diff ~previous counter =
    let common =
      Seq.zip (List.to_seq (List.rev previous)) (List.to_seq (List.rev counter))
      |> Seq.take_while (fun (a, b) -> Fdo_counter.Position_hash.equal a b)
      |> Seq.length
    in
    let push = List.length counter - common in
    { drop = List.length previous - common;
      push = List.filteri (fun i _ -> i < push) counter
    }

  let apply ~previous { drop; push } =
    if drop > List.length previous
    then None
    else Some (push @ List.filteri (fun i _ -> i >= drop) previous)

  let next ~previous action =
    Option.value (Action.counter action) ~default:previous
end
