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

module Position_hash = Fdo_counter_identity.Position_hash
module Body_hash = Fdo_counter_identity.Body_hash
module Name = Fdo_counter_identity.Name
module Function = Fdo_counter_identity.Function
module Position = Fdo_counter_identity.Position

module Hashed = struct
  type t = Position_hash.t list
end

(* CR-someday yusumez: Counters can only attach to certain constructs (entry,
   call, branch). When said constructs get optimised away or get lowered to
   something that a counter cannot attach to, they get dropped. Cases where this
   happens include inlined calls, branches whose outcome is known, self tail
   calls that become jumps, and switches that become a table lookup. Their
   counts should then be unknown instead of zero.

   Preliminary benchmarking suggests that roughly 1 in 5 of all counters get
   dropped, where most of that number comes from inlined calls. Most such
   counters are already re-derived using the flow conservation strategy in the
   prototype, so the merit of keeping track of them at all is low.

   Should this prove to be a nuisance against our expectations, a potential
   solution is to add some way to attach counters to straight-line code. The
   profile can support this easily since it visits every address between a taken
   branch and the next one. However, an inserted instruction/primitive must not
   stop optimizations such as merging blocks to make sure codegen doesn't change
   with counters. *)

type t =
  { position : Position.t;
    inlining_stack : Position.t list
  }

let of_position position = { position; inlining_stack = [] }

let position t = t.position

let inlining_stack t = t.inlining_stack

let inline t ~at =
  if not (Position.is_call at.position)
  then
    Misc.fatal_errorf "Fdo_counter.inline: %s is not a call site"
      (Position.to_string at.position);
  { t with
    inlining_stack = t.inlining_stack @ (at.position :: at.inlining_stack)
  }

let compare a b =
  match Position.compare a.position b.position with
  | 0 -> List.compare Position.compare a.inlining_stack b.inlining_stack
  | c -> c

let equal a b = Int.equal (compare a b) 0

(* Only the outermost position belongs to the copied function. Inner positions
   belong to callees inlined into it and keep their identities. *)
let specialize t ~at =
  let specialize_position position =
    Position.specialize position ~at:(at.position :: at.inlining_stack)
  in
  match List.rev t.inlining_stack with
  | [] -> { t with position = specialize_position t.position }
  | outermost :: inner ->
    { t with
      inlining_stack = List.rev (specialize_position outermost :: inner)
    }

let to_string { position; inlining_stack } =
  position :: inlining_stack
  |> List.map Position.to_string
  |> String.concat " <- "

let print ppf t = Format.fprintf ppf "%s" (to_string t)

let hash { position; inlining_stack } =
  List.map Position.hash (position :: inlining_stack)

module Tbl = Hashtbl.Make (struct
  type nonrec t = t

  let equal = equal

  let hash counter = Hashtbl.hash (hash counter)
end)

let add_all existing counters =
  match existing, counters with
  | _, [] -> existing
  | [], [_] -> counters
  | _, _ :: _ ->
    let seen = Tbl.create 16 in
    List.iter (fun counter -> Tbl.replace seen counter ()) existing;
    let added =
      List.fold_left
        (fun added counter ->
          if Tbl.mem seen counter
          then added
          else (
            Tbl.add seen counter ();
            counter :: added))
        [] counters
    in
    existing @ List.rev added
