(* Generation of sentences from the LR automaton.

   Targets. A decision of the automaton is a state and a lookahead terminal,
   with the action taken. Targets are the (state, terminal) pairs with an
   action, in the states that consult the lookahead, and the states with a
   default reduction (whose decision does not depend on the lookahead). Among
   them, the decisions that were resolved by a precedence declaration
   (shift/reduce or reduce/reduce conflicts, see [Automaton.conflicts]) are
   counted separately, as well as the errors that %nonassoc introduces.

   Coverage-directed generation explores the configurations (stacks) of the
   automaton breadth-first from each entry point, feeding every terminal that is
   not immediately an error, and records the first, hence shortest, prefix that
   takes each decision. Configurations are merged when their context keys (see
   [context_key]) coincide, which keeps the exploration finite. Each recorded
   prefix that takes a decision not yet covered by an accepted sentence is
   completed into a whole sentence by a shortest completion, computed from the
   kernel items of the states of the stack and the minimal yields of the
   nonterminals. *)

open Automaton

type sentence =
  { entry : string;
    terms : int list
  }

(* Sets of (state, lookahead) pairs, as flat arrays indexed by the state and by
   the terminal plus one, or zero for no lookahead. *)
module Keys = struct
  type t =
    { width : int;
      bits : Bytes.t
    }

  let create (a : Automaton.t) =
    let width = Array.length a.terminals + 1 in
    { width; bits = Bytes.make (width * Array.length a.states) '\000' }

  let key s k l = (k * s.width) + match l with None -> 0 | Some t -> t + 1

  let mem s k = Bytes.get s.bits k <> '\000'

  let add s k = Bytes.set s.bits k '\001'

  let state s k = k / s.width

  let lookahead s k =
    let r = k mod s.width in
    if r = 0 then None else Some (r - 1)

  let fold f s acc =
    let r = ref acc in
    Bytes.iteri (fun k c -> if c <> '\000' then r := f k !r) s.bits;
    !r

  let cardinal s = fold (fun _ n -> n + 1) s 0

  let count_in s sub = fold (fun k n -> if mem sub k then n + 1 else n) s 0
end

type coverage =
  { decisions : Keys.t; (* the targets *)
    conflicts : Keys.t; (* decisions resolved by precedence *)
    eliminated : Keys.t; (* errors introduced by precedence *)
    interesting : Keys.t; (* decisions, conflicts and eliminated *)
    productions : int;
    covered_accept : Keys.t; (* in accepted sentences *)
    covered_any : Keys.t; (* in any sentence *)
    prods_covered : (int, unit) Hashtbl.t;
    attempts : (int, int) Hashtbl.t
  }

let targets (a : Automaton.t) =
  let decisions = Keys.create a and conflicts = Keys.create a in
  let eliminated = Keys.create a and interesting = Keys.create a in
  let conf = Automaton.conflicts a in
  Array.iter
    (fun st ->
      let s = st.number in
      let add set l =
        let k = Keys.key set s l in
        Keys.add set k;
        Keys.add interesting k
      in
      (match st.default with
      | Some _ -> add decisions None
      | None ->
        Array.iteri
          (fun t n ->
            if (n >= 0 || st.reduce.(t) >= 0) && t <> a.error_terminal
            then add decisions (Some t))
          st.shift);
      List.iter
        (fun t ->
          if st.default <> None || st.shift.(t) >= 0 || st.reduce.(t) >= 0
          then add conflicts (Some t)
          else add eliminated (Some t))
        conf.(s))
    a.states;
  { decisions;
    conflicts;
    eliminated;
    interesting;
    productions = Array.length a.productions;
    covered_accept = Keys.create a;
    covered_any = Keys.create a;
    prods_covered = Hashtbl.create 3000;
    attempts = Hashtbl.create 10_000
  }

(* The interesting keys of a decision: the decision itself, and for states with
   a default reduction, the state. *)
let iter_keys (a : Automaton.t) cov (d : Lr.decision) f =
  let raw = Keys.key cov.decisions d.state d.lookahead in
  if Keys.mem cov.interesting raw then f raw;
  match a.states.(d.state).default, d.lookahead with
  | Some _, Some _ -> f (Keys.key cov.decisions d.state None)
  | _ -> ()

let error_key cov stack t = Keys.key cov.decisions (List.hd stack) (Some t)

(* Record the decisions taken on a sentence. Returns whether it is accepted by
   the automaton (ignoring semantic actions). *)
let record (a : Automaton.t) cov s =
  let seen = ref [] in
  let visit (d : Lr.decision) =
    iter_keys a cov d (fun k -> seen := k :: !seen);
    match d.action with
    | C_reduce p -> Hashtbl.replace cov.prods_covered p ()
    | C_shift _ | C_accept -> ()
  in
  let res, consumed = Lr.run a ~visit s.entry s.terms in
  let accepted = res = Lr.Accepted && consumed = List.length s.terms in
  (match res with
  | Lr.Error stack ->
    let k = error_key cov stack (List.nth s.terms consumed) in
    if Keys.mem cov.eliminated k then seen := k :: !seen
  | Lr.Accepted | Lr.Need_input _ -> ());
  List.iter
    (fun k ->
      Keys.add cov.covered_any k;
      if accepted || Keys.mem cov.eliminated k
      then Keys.add cov.covered_accept k)
    !seen;
  accepted

(* Shortest completions. *)

type completer =
  { a : Automaton.t;
    yields : int list option array (* per nonterminal *)
  }

let completer (a : Automaton.t) = { a; yields = Lr.min_yields a }

let yield_of c syms =
  try
    Some
      (List.concat_map
         (function
           | T t -> if t = c.a.error_terminal then raise Exit else [t]
           | N x -> (
             match c.yields.(x) with Some y -> y | None -> raise Exit))
         syms)
  with Exit -> None

(* The shortest completion of a stack (top first), by Dijkstra's algorithm on
   the nodes (k, top), which stand for the stack made of the k bottom states of
   the original stack and of the state [top]. From a node, a kernel item [A -> a
   . b] of [top] leads, after a yield of [b], to the node where [a] is popped
   and the goto on [A] is pushed. *)
let complete c stack =
  let a = c.a in
  let st = Array.of_list (List.rev stack) in
  let len = Array.length st in
  let dist = Hashtbl.create 64 in
  let module Q = Set.Make (struct
    type t = int * int * int * int * int list

    (* cost, k, top, unique id, yield reversed *)
    let compare (c1, k1, t1, i1, _) (c2, k2, t2, i2, _) =
      if c1 <> c2
      then Int.compare c1 c2
      else if k1 <> k2
      then Int.compare k1 k2
      else if t1 <> t2
      then Int.compare t1 t2
      else Int.compare i1 i2
  end) in
  let id = ref 0 in
  let q = ref (Q.singleton (0, len - 1, st.(len - 1), 0, [])) in
  let result = ref None in
  while !result = None && not (Q.is_empty !q) do
    let ((cost, k, top, _, acc) as e) = Q.min_elt !q in
    q := Q.remove e !q;
    if not (Hashtbl.mem dist (k, top))
    then begin
      Hashtbl.add dist (k, top) cost;
      if match a.states.(top).default with Some Accept -> true | _ -> false
      then result := Some (List.rev acc)
      else
        List.iter
          (fun (p, dot, _) ->
            let prod = a.productions.(p) in
            if dot > 0 && dot <= k
            then
              let below = st.(k - dot) in
              match Hashtbl.find_opt a.states.(below).goto prod.lhs with
              | None -> ()
              | Some top' -> (
                let beta =
                  Array.to_list
                    (Array.sub prod.rhs dot (Array.length prod.rhs - dot))
                in
                match yield_of c beta with
                | None -> ()
                | Some y ->
                  let k' = k - dot + 1 in
                  if not (Hashtbl.mem dist (k', top'))
                  then begin
                    incr id;
                    q
                      := Q.add
                           ( cost + List.length y,
                             k',
                             top',
                             !id,
                             List.rev_append y acc )
                           !q
                  end))
          a.states.(top).kernel
    end
  done;
  !result

let usable_terminals (a : Automaton.t) =
  List.init (Array.length a.terminals) Fun.id
  |> List.filter (fun t -> t <> a.error_terminal && t <> a.end_terminal)

(* A completion that the automaton accepts: the shortest completion if it does,
   otherwise a best-first search over terminals, guided by the length of the
   shortest completions, within [budget] expansions. The shortest completion can
   be rejected because precedence declarations remove sentences from the
   language, and because LALR lookaheads are approximate. *)
let accepted_completion c ~budget stack =
  let a = c.a in
  let ok stack rest = Lr.run_from a stack rest = Lr.Accepted in
  match complete c stack with
  | Some rest when ok stack rest -> Some rest
  | first -> (
    if budget = 0
    then first
    else
      let terminals = usable_terminals a in
      let module Q = Set.Make (struct
        type t = int * int * int list * int list

        (* estimate, unique id, stack, terminals reversed *)
        let compare (e1, i1, _, _) (e2, i2, _, _) =
          if e1 <> e2 then Int.compare e1 e2 else Int.compare i1 i2
      end) in
      let id = ref 0 in
      let q = ref Q.empty in
      let push g stack acc =
        match complete c stack with
        | Some rest ->
          incr id;
          q := Q.add (g + List.length rest, !id, stack, acc) !q
        | None -> ()
      in
      push 0 stack [];
      let result = ref None and expansions = ref 0 in
      while !result = None && (not (Q.is_empty !q)) && !expansions < budget do
        let ((_, _, stack, acc) as e) = Q.min_elt !q in
        q := Q.remove e !q;
        incr expansions;
        (match complete c stack with
        | Some rest when ok stack rest -> result := Some (List.rev acc @ rest)
        | _ -> ());
        if !result = None
        then
          List.iter
            (fun t ->
              if !result = None
              then
                match Lr.feed a ~visit:Lr.no_visit stack t with
                | Lr.Accepted -> result := Some (List.rev (t :: acc))
                | Lr.Need_input s -> push (List.length acc + 1) s (t :: acc)
                | Lr.Error _ -> ())
            terminals
      done;
      match !result with Some r -> Some r | None -> first)

(* The part of a stack that determines the future reductions, up to [depth]: the
   top state, and recursively the states below the right-hand sides of its
   kernel items, which is where the gotos happen when these items are reduced.
   Configurations with the same key are merged. *)
let context_key (a : Automaton.t) stack depth =
  let b = Buffer.create 32 in
  let rec go stack depth =
    match stack with
    | [] -> Buffer.add_char b 'e'
    | top :: _ ->
      Buffer.add_uint16_le b top;
      if depth > 0
      then begin
        let dots =
          List.sort_uniq compare
            (List.map (fun (_, dot, _) -> dot) a.states.(top).kernel)
        in
        List.iter
          (fun j ->
            let rec drop n l =
              if n = 0
              then l
              else match l with [] -> [] | _ :: r -> drop (n - 1) r
            in
            Buffer.add_char b '(';
            go (drop j stack) (depth - 1);
            Buffer.add_char b ')')
          dots
      end
  in
  go stack depth;
  Buffer.contents b

(* Breadth-first exploration. Calls [witness entry prefix result] (prefix
   reversed, last terminal first) for each prefix that takes a decision not seen
   before. *)
let explore (a : Automaton.t) cov ~depth ~max_nodes ~entries ~witness =
  let seen = Keys.create a in
  let terminals = usable_terminals a in
  (* The terminals that are not immediately an error: after the default
     reductions, which do not depend on the lookahead, those on which the state
     has an action. All terminals when one of these states has a conflict, to
     see the errors introduced by precedence. *)
  let with_conflict = Array.make (Array.length a.states) false in
  let mark set =
    ignore
      (Keys.fold (fun k () -> with_conflict.(Keys.state set k) <- true) set ()
        : unit)
  in
  mark cov.conflicts;
  mark cov.eliminated;
  let actions =
    Array.map
      (fun st ->
        let has_action t = st.shift.(t) >= 0 || st.reduce.(t) >= 0 in
        List.filter has_action terminals)
      a.states
  in
  let rec viable stack =
    let s = List.hd stack in
    if with_conflict.(s)
    then terminals
    else
      match a.states.(s).default with
      | Some (Reduce_after_reading p | Reduce_without_reading p) ->
        viable (Lr.reduce a stack p)
      | Some Accept -> []
      | None -> actions.(s)
  in
  List.iter
    (fun entry ->
      let visited = Hashtbl.create 10_000 in
      let q = Queue.create () in
      let start = Lr.start a entry in
      Queue.add (start, []) q;
      Hashtbl.add visited (context_key a start depth) ();
      let nodes = ref 0 in
      while (not (Queue.is_empty q)) && !nodes < max_nodes do
        let stack, prefix = Queue.pop q in
        incr nodes;
        List.iter
          (fun t ->
            let fresh = ref false in
            let note k =
              if not (Keys.mem seen k)
              then begin
                Keys.add seen k;
                fresh := true
              end
            in
            let visit d = iter_keys a cov d note in
            let res = Lr.feed a ~visit stack t in
            (match res with
            | Lr.Error s ->
              let k = error_key cov s t in
              if Keys.mem cov.eliminated k then note k
            | Lr.Accepted | Lr.Need_input _ -> ());
            if !fresh then witness entry (t :: prefix) res;
            match res with
            | Lr.Need_input s ->
              let key = context_key a s depth in
              if not (Hashtbl.mem visited key)
              then begin
                Hashtbl.add visited key ();
                Queue.add (s, t :: prefix) q
              end
            | Lr.Accepted | Lr.Error _ -> ())
          (viable stack)
      done)
    entries

let coverage_directed (a : Automaton.t) ?(depth = 1) ?(max_nodes = max_int)
    ?(max_attempts = 2) ?(search = 0) cov =
  let c = completer a in
  let witnesses = ref [] in
  let entries = List.map fst a.entries in
  explore a cov ~depth ~max_nodes ~entries ~witness:(fun entry prefix res ->
      witnesses := (entry, prefix, res) :: !witnesses);
  let sentences = ref [] in
  List.iter
    (fun (entry, prefix, res) ->
      (* Does this prefix take a decision that is not covered yet, and has not
         been attempted too many times? *)
      let terms = List.rev prefix in
      let new_target = ref false in
      let consider k =
        let n = Option.value (Hashtbl.find_opt cov.attempts k) ~default:0 in
        if (not (Keys.mem cov.covered_accept k)) && n < max_attempts
        then begin
          new_target := true;
          Hashtbl.replace cov.attempts k (n + 1)
        end
      in
      let r, consumed =
        Lr.run a ~visit:(fun d -> iter_keys a cov d consider) entry terms
      in
      (match r with
      | Lr.Error s ->
        let k = error_key cov s (List.nth terms consumed) in
        if Keys.mem cov.eliminated k then consider k
      | Lr.Accepted | Lr.Need_input _ -> ());
      if !new_target
      then begin
        let s =
          match res with
          | Lr.Need_input stack -> (
            match accepted_completion c ~budget:search stack with
            | Some rest -> { entry; terms = terms @ rest }
            | None -> { entry; terms })
          | Lr.Accepted | Lr.Error _ -> { entry; terms }
        in
        ignore (record a cov s : bool);
        sentences := s :: !sentences
      end)
    (List.rev !witnesses);
  List.rev !sentences

(* Random sentences: random walks of the automaton, of a random length below
   [max_len], completed by a shortest completion. *)
let random (a : Automaton.t) ~seed ~count ~max_len cov =
  let c = completer a in
  let rs = Random.State.make [| seed |] in
  let entries = Array.of_list (List.map fst a.entries) in
  let terminals = usable_terminals a in
  List.init count (fun i ->
      let entry =
        (* Mostly implementations, which cover most of the grammar. *)
        if i mod 4 = 0
        then entries.(Random.State.int rs (Array.length entries))
        else "implementation"
      in
      let len = 1 + Random.State.int rs max_len in
      let rec walk stack acc n =
        if n = 0
        then stack, acc
        else
          let viable =
            List.filter_map
              (fun t ->
                match Lr.feed a ~visit:Lr.no_visit stack t with
                | Lr.Need_input s -> Some (t, s)
                | Lr.Accepted | Lr.Error _ -> None)
              terminals
          in
          match viable with
          | [] -> stack, acc
          | _ ->
            let t, s =
              List.nth viable (Random.State.int rs (List.length viable))
            in
            walk s (t :: acc) (n - 1)
      in
      let stack, acc = walk (Lr.start a entry) [] len in
      let terms = List.rev acc @ Option.value (complete c stack) ~default:[] in
      let s = { entry; terms } in
      ignore (record a cov s : bool);
      s)

let percent n d = if d = 0 then 100. else 100. *. float n /. float d

let report_coverage ppf (a : Automaton.t) cov =
  let nd = Keys.cardinal cov.decisions in
  let acc = Keys.count_in cov.decisions cov.covered_accept in
  let any = Keys.count_in cov.decisions cov.covered_any in
  let nc = Keys.cardinal cov.conflicts in
  let cacc = Keys.count_in cov.conflicts cov.covered_accept in
  let cany = Keys.count_in cov.conflicts cov.covered_any in
  let ne = Keys.cardinal cov.eliminated in
  let ce = Keys.count_in cov.eliminated cov.covered_any in
  let states_cov = Hashtbl.create 4000 in
  ignore
    (Keys.fold
       (fun k () ->
         let s = Keys.state cov.covered_accept k in
         Hashtbl.replace states_cov s ())
       cov.covered_accept ()
      : unit);
  let ns = Array.length a.states and sc = Hashtbl.length states_cov in
  let np = cov.productions and pc = Hashtbl.length cov.prods_covered in
  Format.fprintf ppf
    "@[<v>Coverage of the automaton (%d states, %d productions):@,\
    \  states reached in accepted sentences: %d (%.1f%%)@,\
    \  productions reduced: %d/%d (%.1f%%)@,\
    \  decisions (state, lookahead): %d/%d in accepted sentences (%.1f%%), %d \
     (%.1f%%) in any sentence@,\
    \  decisions resolved by precedence: %d/%d in accepted sentences (%.1f%%), \
     %d (%.1f%%) in any@,\
    \  errors introduced by precedence (%%nonassoc): %d/%d (%.1f%%)@]@."
    ns np sc (percent sc ns) pc np (percent pc np) acc nd (percent acc nd) any
    (percent any nd) cacc nc (percent cacc nc) cany (percent cany nc) ce ne
    (percent ce ne)

let uncovered (a : Automaton.t) cov =
  Keys.fold
    (fun k acc ->
      if Keys.mem cov.covered_accept k
      then acc
      else
        let s = Keys.state cov.decisions k in
        Printf.sprintf "%s on %s%s" (describe_state a s)
          (match Keys.lookahead cov.decisions k with
          | None -> "(default reduction)"
          | Some t -> a.terminals.(t))
          (if Keys.mem cov.covered_any k then " (only in rejected)" else "")
        :: acc)
    cov.decisions []
  |> List.sort compare
