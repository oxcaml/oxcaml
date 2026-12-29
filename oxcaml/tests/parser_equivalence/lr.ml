(* A simulator of the LR automaton, without semantic actions. It follows the
   resolved automaton exactly as Menhir's table back-end does, and reports the
   decisions it takes, which is what coverage is measured on. *)

open Automaton

(* A decision: in [state], with lookahead [terminal] (or none, for a reduction
   that does not read the next token), the automaton shifts or reduces. *)
type decision =
  { state : int;
    lookahead : int option;
    action : candidate
  }

type stack = int list (* states, top first *)

type result =
  | Accepted
  | Need_input of stack
  | Error of stack

let reduce (a : Automaton.t) stack p =
  let prod = a.productions.(p) in
  let rec pop n s = if n = 0 then s else pop (n - 1) (List.tl s) in
  let s = pop (Array.length prod.rhs) stack in
  match Hashtbl.find_opt a.states.(List.hd s).goto prod.lhs with
  | Some n -> n :: s
  | None -> failwith "missing goto"

(* Perform the reductions that do not need the next token. *)
let rec settle (a : Automaton.t) ~visit stack =
  let s = List.hd stack in
  match a.states.(s).default with
  | Some (Reduce_without_reading p) ->
    visit { state = s; lookahead = None; action = C_reduce p };
    settle a ~visit (reduce a stack p)
  | Some Accept ->
    visit { state = s; lookahead = None; action = C_accept };
    Accepted
  | Some (Reduce_after_reading _) | None -> Need_input stack

(* Feed the terminal [t] to a configuration that needs input. *)
let rec feed (a : Automaton.t) ~visit stack t =
  let s = List.hd stack in
  let st = a.states.(s) in
  match st.default with
  | Some (Reduce_after_reading p | Reduce_without_reading p) ->
    visit { state = s; lookahead = Some t; action = C_reduce p };
    feed a ~visit (reduce a stack p) t
  | Some Accept ->
    visit { state = s; lookahead = Some t; action = C_accept };
    Accepted
  | None ->
    let n = st.shift.(t) in
    if n >= 0
    then begin
      visit { state = s; lookahead = Some t; action = C_shift n };
      settle a ~visit (n :: stack)
    end
    else
      let p = st.reduce.(t) in
      if p >= 0
      then begin
        visit { state = s; lookahead = Some t; action = C_reduce p };
        feed a ~visit (reduce a stack p) t
      end
      else Error stack

let no_visit (_ : decision) = ()

let start (a : Automaton.t) entry =
  match settle a ~visit:no_visit [List.assoc entry a.entries] with
  | Need_input s -> s
  | Accepted | Error _ -> failwith "entry point accepts the empty input"

(* Run terminals from a configuration. *)
let run_from (a : Automaton.t) stack terminals =
  let rec go stack = function
    | [] -> Need_input stack
    | t :: rest -> (
      match feed a ~visit:no_visit stack t with
      | Need_input s -> go s rest
      | Accepted -> if rest = [] then Accepted else Error stack
      | Error s -> Error s)
  in
  go stack terminals

(* Run a whole sentence of terminals. Returns the result and the number of
   terminals consumed. *)
let run (a : Automaton.t) ?(visit = no_visit) entry terminals =
  let rec go stack i = function
    | [] -> Need_input stack, i
    | t :: rest -> (
      match feed a ~visit stack t with
      | Need_input s -> go s (i + 1) rest
      | Accepted -> Accepted, i + 1
      | Error s -> Error s, i)
  in
  go (start a entry) 0 terminals

(* The minimal yield of each nonterminal: a shortest sentence of terminals that
   it derives, avoiding [error]. *)
let min_yields (a : Automaton.t) =
  let n = Array.length a.nonterminals in
  let best = Array.make n None in
  let changed = ref true in
  let cost = function
    | T t -> if t = a.error_terminal then None else Some 1
    | N x -> Option.map List.length best.(x)
  in
  while !changed do
    changed := false;
    Array.iter
      (fun p ->
        let total =
          Array.fold_left
            (fun acc s ->
              match acc, cost s with
              | Some acc, Some c -> Some (acc + c)
              | _ -> None)
            (Some 0) p.rhs
        in
        match total with
        | None -> ()
        | Some c ->
          let better =
            match best.(p.lhs) with None -> true | Some y -> c < List.length y
          in
          if better
          then begin
            let y =
              Array.to_list p.rhs
              |> List.concat_map (function
                | T t -> [t]
                | N x -> Option.get best.(x))
            in
            best.(p.lhs) <- Some y;
            changed := true
          end)
      a.productions
  done;
  best
