(* Ported from Leo White (AI)'s coverage tests, with the internals of [Mode]
   that they need exposed in [Mode.For_testing]. *)

(* Morphism composition agrees with applying the morphisms in sequence, for
   compositions of two to four morphisms: one or both sides of [compose] can
   themselves be compositions, which have shapes that the generated morphisms
   don't (such as constants and unsimplified compositions).
   ([testsuite/tests/typing-modes/test_morph_compose.ml] checks all pairs of
   generated morphisms.)

   [compose] dispatches on the outermost morphisms of each side, so each side is
   one morphism of each shape: the same source, the same first and last morphism
   in its printed form, ignoring constants. *)

open Mode.For_testing.Lattices_mono

let str pp x = Format_doc.asprintf "%a" pp x

(* E.g. "meet(local) . regional_to_local . imply(global)" has shape "meet() ...
   imply()". The constant morphisms to the bounds keep their constant, as they
   are represented apart from the other constants. *)
let shape (type b) (dst : b obj) (f : (_, b, _) morph) =
  let s = str (print_morph dst) f in
  let bound x = s = "const_" ^ str (print dst) x in
  if bound (min dst) || bound (max dst)
  then s
  else if String.starts_with ~prefix:"const_" s
  then "const"
  else
    let without_constants =
      let b = Buffer.create (String.length s) in
      let depth = ref 0 in
      String.iter
        (fun ch ->
          if ch = '('
          then (
            if !depth = 0 then Buffer.add_string b "()";
            incr depth)
          else if ch = ')'
          then decr depth
          else if !depth = 0
          then Buffer.add_char b ch)
        s;
      Buffer.contents b
    in
    match String.split_on_char '.' without_constants with
    | [] | [_] -> without_constants
    | first :: rest -> first ^ "..." ^ List.nth rest (List.length rest - 1)

(* The first and the last morphism of each shape (and source) in [l]: their
   constants are usually at opposite ends of the lattice. *)
let first_and_last_of_each_shape ?(last = true) (type b) (dst : b obj)
    (l : b to_ list) =
  let first_of_each l =
    let seen = Hashtbl.create 64 in
    List.filter
      (fun (To f) ->
        let key = str print_obj (src dst f), shape dst f in
        if Hashtbl.mem seen key
        then false
        else (
          Hashtbl.add seen key ();
          true))
      l
  in
  let firsts = first_of_each l in
  if last
  then
    firsts
    @ List.filter
        (fun m -> not (List.memq m firsts))
        (first_of_each (List.rev l))
  else firsts

type packed = P : 'b obj * 'b to_ list -> packed

type morphs = { morphs : 'b. 'b obj -> 'b to_ list }

(* [memo m] caches [m.morphs dst] for each object [dst]. *)
let memo { morphs } =
  let cache = ref [] in
  let rec find : type b. b obj -> packed list -> b to_ list =
   fun dst -> function
     | [] ->
       let l = morphs dst in
       cache := P (dst, l) :: !cache;
       l
     | P (o, l) :: rest -> (
       match equal_obj o dst with
       | Misc.Is_eq -> (l : b to_ list)
       | Misc.Is_not_eq -> find dst rest)
  in
  { morphs = (fun dst -> find dst !cache) }

let generated =
  memo
    { morphs =
        (fun dst ->
          first_and_last_of_each_shape ~last:false dst
            (morphs_to ~full:false dst))
    }

let generated_both =
  memo
    { morphs =
        (fun dst ->
          first_and_last_of_each_shape dst (morphs_to ~full:false dst))
    }

let composed =
  memo
    { morphs =
        (fun dst ->
          List.concat_map
            (fun (To f) ->
              let mid = src dst f in
              List.map
                (fun (To g) -> To (compose dst f g))
                (generated.morphs mid))
            (generated.morphs dst)
          |> first_and_last_of_each_shape ~last:false dst)
    }

let failures = ref []

(* [compose dst f g] agrees with applying [g] then [f], for each [g] in [gs] at
   the source of [f]. *)
let check (type c) (dst : c obj) gs (To f : c to_) =
  let mid = src dst f in
  List.iter
    (fun (To g) ->
      let fg = compose dst f g in
      List.iter
        (fun x ->
          if not (equal dst (apply dst fg x) (apply dst f (apply mid g x)))
          then
            failures
              := Format_doc.asprintf "%a after %a" (print_morph dst) f
                   (print_morph mid) g
                 :: !failures)
        (get_elements ~full:false (src mid g)))
    (gs.morphs mid)

(* Every [k]th element, keeping at most about [n]. *)
let sample n l =
  let k = Int.max 1 (List.length l / n) in
  List.filteri (fun i _ -> i mod k = 0) l

let () =
  List.iter
    (fun (Obj dst) ->
      List.iter (check dst generated_both) (generated_both.morphs dst);
      List.iter (check dst composed) (generated.morphs dst);
      List.iter (check dst generated) (composed.morphs dst);
      List.iter (check dst composed) (sample 4 (composed.morphs dst)))
    all_objs;
  match !failures with
  | [] ->
    print_endline
      "Compositions of two to four morphisms agree with applying each morphism \
       in sequence."
  | l ->
    Printf.printf "Compositions that disagree (%d), e.g.\n" (List.length l);
    List.iteri (fun i s -> if i < 5 then Printf.printf "  %s\n" s) (List.rev l)
