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

[@@@ocaml.warning "+a-40-41-42"]

open! Int_replace_polymorphic_compare
module DLL = Doubly_linked_list

module Bound = struct
  include Fdo_profile.Bound

  let is_exact { lower; upper; _ } = Float.equal lower upper

  let sum bounds =
    List.fold_left
      (fun acc b ->
        { lower = acc.lower +. b.lower;
          upper = acc.upper +. b.upper;
          estimate = None
        })
      { lower = 0.; upper = 0.; estimate = None }
      bounds

  (* Set [t]'s interval to [lower, upper] and clamp its estimate accordingly. *)
  let within { estimate; _ } ~lower ~upper =
    { lower;
      upper;
      estimate =
        Option.map (fun e -> Float.min upper (Float.max lower e)) estimate
    }

  (* Intersects [a] and [b], keeping the smaller estimate. If they are disjoint,
     returns the lower interval. *)
  let meet a b =
    let lower = Float.max a.lower b.lower
    and upper = Float.min a.upper b.upper in
    if Float.compare lower upper <= 0
    then
      let estimate =
        match a.estimate, b.estimate with
        | Some x, Some y -> Some (Float.min x y)
        | (Some _ as estimate), None | None, estimate -> estimate
      in
      within { lower; upper; estimate } ~lower ~upper
    else if Float.compare a.upper b.upper <= 0
    then a
    else b
end

(* Edges with FDO counters start with bounds from the profile. All other edges
   start unbounded.

   We solve for exact counts by alternating two steps until no edge is open:

   - Propagate flow conservation at each block to a fixed point, clamping every
   edge (including measured ones) to what the rest of its block allows.

   - Settle the remaining open edges on one side of a block (see
   [settle_side]). *)

(* CR-someday yusumez: Counts that contradict each other are not reported. They
   come from the counters of removed calls and branches that Simplify fails to
   move to an edge, or moves to an edge with another count (see the CRs in
   [Fdo_orphans] and [Simplify_switch_expr.rebuild_arm]). *)
(* CR-soon yusumez: Measure the impact of the solver on the quality of the
   layouts. *)

type edge =
  | Entry  (** into the entry block, from the callers *)
  | Edge of Label.t * Label.t  (** normal or exceptional successor edge *)
  | Exit of Label.t  (** out of a block without successors *)
  | Escape of Label.t  (** exceptions raised past the function *)

let is_self_loop = function
  | Edge (src, dst) -> Label.equal src dst
  | Entry | Exit _ | Escape _ -> false

let equal_edge a b =
  match a, b with
  | Entry, Entry -> true
  | Edge (src1, dst1), Edge (src2, dst2) ->
    Label.equal src1 src2 && Label.equal dst1 dst2
  | Exit a, Exit b | Escape a, Escape b -> Label.equal a b
  | (Entry | Edge _ | Exit _ | Escape _), _ -> false

module Edge_tbl = Hashtbl.Make (struct
  type t = edge

  let equal = equal_edge

  let hash = function
    | Entry -> 0
    | Edge (src, dst) -> (Label.to_int src * 65599) + Label.to_int dst + 1
    | Exit label -> (Label.to_int label * 65599) + 2
    | Escape label -> (Label.to_int label * 65599) + 3
end)

(* The edges around every block. A self loop is on both sides. *)
type incidence =
  { incoming : edge list;
    outgoing : edge list
  }

let incidence (cfg : Cfg.t) ~order =
  let table = Label.Tbl.create (Label.Tbl.length cfg.blocks) in
  List.iter
    (fun label ->
      Label.Tbl.replace table label { incoming = []; outgoing = [] })
    order;
  let add_incoming label edge =
    let i = Label.Tbl.find table label in
    Label.Tbl.replace table label { i with incoming = edge :: i.incoming }
  in
  List.iter
    (fun src ->
      let block = Cfg.get_block_exn cfg src in
      let successors =
        Label.Set.elements (Cfg.successor_labels ~normal:true ~exn:true block)
      in
      let outgoing =
        match successors with
        | [] -> [Exit src]
        | _ :: _ ->
          List.map (fun dst -> Edge (src, dst)) successors
          @ if Cfg.can_raise_interproc block then [Escape src] else []
      in
      List.iter
        (fun edge ->
          match edge with
          | Edge (_, dst) -> add_incoming dst edge
          | Entry | Exit _ | Escape _ -> ())
        outgoing;
      let i = Label.Tbl.find table src in
      Label.Tbl.replace table src { i with outgoing })
    order;
  add_incoming cfg.entry_label Entry;
  table

let print_counters ppf counters =
  List.iter
    (fun counter -> Format.fprintf ppf " [%a]" Fdo_counter.print counter)
    counters

let entry_counters (cfg : Cfg.t) =
  match cfg.fun_fdo_entry_annotation with
  | None -> []
  | Some entry -> Fdo_annotation.to_list (Fdo_annotation.Entry.counters entry)

let body_status profile (cfg : Cfg.t) =
  Option.map
    (fun (entry : Fdo_annotation.Entry.t) ->
      Fdo_profile.body_status profile
        ~function_:(Fdo_annotation.Entry.function_ entry)
        ~body_hash:entry.body_hash)
    cfg.fun_fdo_entry_annotation

(* Intersects the profile bounds of an edge's counters. A [shared] counter
   appears on multiple edges, so its count is their total and only gives an
   upper bound for each edge. *)
let bounds_of_counters profile ~shared counters =
  let bound counter =
    let bound = Fdo_profile.count profile counter in
    if shared counter
    then { Bound.lower = 0.; upper = bound.upper; estimate = None }
    else bound
  in
  match List.sort_uniq Fdo_counter.compare counters with
  | [] -> Bound.unbounded
  | counter :: counters ->
    List.fold_left
      (fun acc counter -> Bound.meet acc (bound counter))
      (bound counter) counters

(* Returns a block's branch targets in first-occurrence order with their
   counters, or [[]] if no branch carries counters. *)
let counted_edges (block : Cfg.basic_block) =
  let successors = Cfg.branch_successors block.terminator.desc in
  if
    List.for_all
      (fun (successor : Cfg.successor) ->
        Fdo_annotation.is_empty successor.fdo_annotation)
      successors
  then []
  else
    let edges : (Label.t * Fdo_counter.t list ref) list ref = ref [] in
    List.iter
      (fun (successor : Cfg.successor) ->
        match
          List.find_opt
            (fun (dst, _) -> Label.equal dst successor.target)
            !edges
        with
        | Some (_, counters) ->
          counters
            := !counters @ Fdo_annotation.to_list successor.fdo_annotation
        | None ->
          edges
            := ( successor.target,
                 ref (Fdo_annotation.to_list successor.fdo_annotation) )
               :: !edges)
      successors;
    List.rev_map (fun (dst, counters) -> dst, !counters) !edges

let edge_counters (cfg : Cfg.t) =
  let table : (Label.t * Fdo_counter.t list) list Label.Tbl.t =
    Label.Tbl.create 16
  in
  Cfg.iter_blocks cfg ~f:(fun src block ->
      match counted_edges block with
      | [] -> ()
      | edges ->
        Label.Tbl.replace table src
          (List.map
             (fun (dst, counters) ->
               dst, List.sort_uniq Fdo_counter.compare counters)
             edges));
  table

let counters_of edge_counters src dst =
  match Label.Tbl.find_opt edge_counters src with
  | Some edges -> Option.value (List.assoc_opt dst edges) ~default:[]
  | None -> []

let profile_bounds profile (cfg : Cfg.t) =
  let edges =
    Cfg.fold_blocks cfg ~init:[] ~f:(fun src block edges ->
        List.fold_left
          (fun edges (dst, counters) -> (Edge (src, dst), counters) :: edges)
          edges (counted_edges block))
  in
  let edges =
    match entry_counters cfg with
    | [] -> edges
    | counters -> (Entry, counters) :: edges
  in
  let edges_on : int Fdo_counter.Tbl.t = Fdo_counter.Tbl.create 64 in
  List.iter
    (fun (_, counters) ->
      List.iter
        (fun counter ->
          Fdo_counter.Tbl.replace edges_on counter
            (1
            + Option.value
                (Fdo_counter.Tbl.find_opt edges_on counter)
                ~default:0))
        (List.sort_uniq Fdo_counter.compare counters))
    edges;
  let shared counter = Fdo_counter.Tbl.find edges_on counter > 1 in
  let bounds : Bound.t Edge_tbl.t = Edge_tbl.create 64 in
  List.iter
    (fun (edge, counters) ->
      Edge_tbl.replace bounds edge (bounds_of_counters profile ~shared counters))
    edges;
  bounds

type state =
  { cfg : Cfg.t;
    incidence : incidence Label.Tbl.t;
    order : Label.t list;  (** the blocks in layout order *)
    bounds : Bound.t Edge_tbl.t;  (** the current bound of an edge *)
    settled : Bound.t Edge_tbl.t
        (** bound each settled edge had before settling *)
  }

let bound state edge =
  Option.value (Edge_tbl.find_opt state.bounds edge) ~default:Bound.unbounded

let set state edge bound = Edge_tbl.replace state.bounds edge bound

let sum state edges = Bound.sum (List.map (bound state) edges)

let is_open state edge =
  (not (is_self_loop edge)) && not (Bound.is_exact (bound state edge))

(* Cold edges take no executions while warm edges are open. Blocks are only
   marked cold under [-cfg-block-layout]. *)
let is_cold state = function
  | Escape _ -> true
  | Edge (_, dst) -> (Cfg.get_block_exn state.cfg dst).cold
  | Entry | Exit _ -> false

(* Clamps [edge] (on [this] side of a block) to what [other] allows given the
   rest of [this] side. Returns whether the bound changed. *)
let narrow_edge state edge ~this ~other =
  let other = sum state other
  and rest = sum state (List.filter (fun e -> not (equal_edge e edge)) this) in
  let min = Float.max 0. (other.lower -. rest.upper) in
  let max = Float.max min (other.upper -. rest.lower) in
  let clamp x = Float.min max (Float.max min x) in
  let current = bound state edge in
  let lower = clamp current.lower and upper = clamp current.upper in
  let changed =
    not (Float.equal lower current.lower && Float.equal upper current.upper)
  in
  if changed then set state edge (Bound.within current ~lower ~upper);
  changed

let narrow state label =
  let { incoming; outgoing } = Label.Tbl.find state.incidence label in
  let narrow_side this other changed =
    List.fold_left
      (fun changed edge ->
        ((not (is_self_loop edge)) && narrow_edge state edge ~this ~other)
        || changed)
      changed this
  in
  narrow_side incoming outgoing false |> narrow_side outgoing incoming

(* Narrows edges to a fixed point. Capped at [num_edges + 1] passes so an
   unbounded cycle cannot raise lower bounds forever. *)
let propagate state =
  let num_edges =
    1
    + Label.Tbl.fold
        (fun _ { outgoing; _ } acc -> acc + List.length outgoing)
        state.incidence 0
  in
  let rec loop passes =
    let changed =
      List.fold_left
        (fun changed label -> narrow state label || changed)
        false state.order
    in
    if changed && passes > 1 then loop (passes - 1)
  in
  loop (num_edges + 1)

(* Sets [edges] to exact counts by spreading [deficit] evenly above their lower
   bounds, capping at upper bounds and redistributing the remainder. *)
let rec spread state edges deficit =
  match edges with
  | [] -> ()
  | _ :: _ -> (
    let share = deficit /. Float.of_int (List.length edges) in
    let room edge =
      let ({ lower; upper; _ } : Bound.t) = bound state edge in
      upper -. lower
    in
    let full, others =
      List.partition (fun edge -> Float.compare (room edge) share <= 0) edges
    in
    match full with
    | [] ->
      List.iter
        (fun edge ->
          set state edge (Bound.exact ((bound state edge).lower +. share)))
        edges
    | _ :: _ ->
      let used =
        List.fold_left
          (fun used edge ->
            let room = room edge in
            set state edge (Bound.exact (bound state edge).upper);
            used +. room)
          0. full
      in
      spread state others (deficit -. used))

(* Settles open edges on [this] side against [other]. Cold edges stay at their
   lower bound unless no warm edges are open. Remaining edges take their
   estimate if present, and any leftover deficit is spread over the rest. *)
let settle_side state (this, other) =
  let open_ = List.filter (is_open state) this in
  List.iter
    (fun edge -> Edge_tbl.replace state.settled edge (bound state edge))
    open_;
  let cold, warm = List.partition (is_cold state) open_ in
  let receivers, idle =
    match warm with [] -> cold, [] | _ :: _ -> warm, cold
  in
  List.iter
    (fun edge -> set state edge (Bound.exact (bound state edge).lower))
    idle;
  let deficit = (sum state other).lower -. (sum state this).lower in
  let estimated, unestimated =
    List.partition_map
      (fun edge ->
        match (bound state edge).estimate with
        | Some estimate -> Left (edge, estimate)
        | None -> Right edge)
      receivers
  in
  let taken =
    List.fold_left
      (fun taken (edge, estimate) ->
        let lower = (bound state edge).lower in
        set state edge (Bound.exact estimate);
        taken +. (estimate -. lower))
      0. estimated
  in
  spread state unestimated (Float.max 0. (deficit -. taken))

(* Picks the next block side with open edges (in block order), preferring one
   whose other side is already exact so the deficit is known. *)
let next_to_settle state =
  let has_open side = List.exists (is_open state) side in
  let candidates =
    List.concat_map
      (fun label ->
        let { incoming; outgoing } = Label.Tbl.find state.incidence label in
        List.filter
          (fun (this, _) -> has_open this)
          [outgoing, incoming; incoming, outgoing])
      state.order
  in
  match List.find_opt (fun (_, other) -> not (has_open other)) candidates with
  | Some side -> Some side
  | None -> ( match candidates with [] -> None | side :: _ -> Some side)

(* Terminates because settling makes at least one open edge exact and narrowing
   keeps exact bounds exact. *)
let rec solve state =
  propagate state;
  match next_to_settle state with
  | None -> ()
  | Some side ->
    settle_side state side;
    solve state

type t =
  { status : Fdo_profile.Body_status.t option;
        (** [None] for a function without an entry counter *)
    state : state;
    profile_bounds : Bound.t Edge_tbl.t;
        (** the bounds the profile gave, before solving *)
    positions : int Label.Tbl.t
        (** 1-based layout position of each block, for dumps *)
  }

let is_profiled t =
  match t.status with
  | Some (Same_body | Changed_body) -> true
  | Some Unknown_function | None -> false

let compute profile cfg_with_layout =
  let cfg = Cfg_with_layout.cfg cfg_with_layout in
  let order = DLL.to_list (Cfg_with_layout.layout cfg_with_layout) in
  let profile_bounds = profile_bounds profile cfg in
  let state =
    { cfg;
      incidence = incidence cfg ~order;
      order;
      bounds = Edge_tbl.copy profile_bounds;
      settled = Edge_tbl.create 16
    }
  in
  let positions = Label.Tbl.create (List.length order) in
  List.iteri (fun i label -> Label.Tbl.replace positions label (i + 1)) order;
  let t =
    { status = body_status profile cfg; state; profile_bounds; positions }
  in
  if is_profiled t then solve state;
  t

let to_count x = Int64.of_float (Float.round x)

let flow t edges = (sum t.state edges).lower

let block_count t label =
  let { incoming; outgoing } = Label.Tbl.find t.state.incidence label in
  to_count (Float.max (flow t incoming) (flow t outgoing))

let successor_edge_weights t label =
  let block = Cfg.get_block_exn t.state.cfg label in
  List.map
    (fun dst -> dst, to_count (bound t.state (Edge (label, dst))).lower)
    (Label.Set.elements (Cfg.successor_labels ~normal:true ~exn:false block))

let position t label = Label.Tbl.find t.positions label

let print_block t ppf label = Format.pp_print_int ppf (position t label)

let dump_entry ppf (cfg : Cfg.t) =
  List.iter
    (fun counter ->
      Format.fprintf ppf "  entry: [%a]@." Fdo_counter.print counter)
    (entry_counters cfg)

let print_edge t ppf edge =
  let block = print_block t in
  match edge with
  | Entry ->
    Format.fprintf ppf "  edge entry -> %a" block t.state.cfg.entry_label
  | Edge (src, dst) -> Format.fprintf ppf "  edge %a -> %a" block src block dst
  | Exit src -> Format.fprintf ppf "  edge %a -> exit" block src
  | Escape src -> Format.fprintf ppf "  edge %a -> escape" block src

(* How the solver got the count of an edge. *)
let print_origin t ppf edge =
  let final = bound t.state edge in
  let given =
    Option.value
      (Edge_tbl.find_opt t.profile_bounds edge)
      ~default:Bound.unbounded
  in
  match Edge_tbl.find_opt t.state.settled edge with
  | Some from -> Format.fprintf ppf " (estimated %a)" Bound.print from
  | None ->
    if not (Bound.is_exact given)
    then Format.fprintf ppf " (derived)"
    else if not (Float.equal final.lower given.lower)
    then Format.fprintf ppf " (measured %.0f)" given.lower

let dump ppf t =
  let cfg = t.state.cfg in
  Format.fprintf ppf "*** FDO block frequencies for %s%s@." cfg.fun_name
    (if is_profiled t then "" else ": not profiled");
  Option.iter
    (fun (status : Fdo_profile.Body_status.t) ->
      Format.fprintf ppf "  body: %s@."
        (Fdo_profile.Body_status.to_string status))
    t.status;
  dump_entry ppf cfg;
  let edge_counters = edge_counters cfg in
  let print_edge_counters ppf = function
    | Edge (src, dst) -> print_counters ppf (counters_of edge_counters src dst)
    | Entry | Exit _ | Escape _ -> ()
  in
  if not (is_profiled t)
  then
    List.iter
      (fun src ->
        List.iter
          (fun (dst, _) ->
            let edge = Edge (src, dst) in
            Format.fprintf ppf "%a%a@." (print_edge t) edge print_edge_counters
              edge)
          (Option.value (Label.Tbl.find_opt edge_counters src) ~default:[]))
      t.state.order
  else (
    List.iter
      (fun label ->
        Format.fprintf ppf "  block %a: %Ld@." (print_block t) label
          (block_count t label))
      t.state.order;
    (* Print edges by decreasing count, breaking ties in block order. *)
    let position = function
      | Entry -> -1, 0
      | Edge (src, dst) -> position t src, position t dst
      | Exit src -> position t src, max_int
      | Escape src -> position t src, max_int - 1
    in
    List.concat_map
      (fun label -> (Label.Tbl.find t.state.incidence label).outgoing)
      t.state.order
    |> List.cons Entry
    |> List.filter (fun edge -> not (is_self_loop edge))
    |> List.sort (fun edge1 edge2 ->
        let c =
          Float.compare (bound t.state edge2).lower (bound t.state edge1).lower
        in
        if c <> 0 then c else Stdlib.compare (position edge1) (position edge2))
    |> List.iter (fun edge ->
        Format.fprintf ppf "%a%a: %.0f%a@." (print_edge t) edge
          print_edge_counters edge (bound t.state edge).lower (print_origin t)
          edge))
