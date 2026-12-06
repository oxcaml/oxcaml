(* Variables of lattice polynomials ([Ldd]), through its interface: rigid
   variables are identified by their names (even when their hashes collide),
   solved variables are inlined wherever they occur, and solving a variable that
   is rigid or already solved is an error. *)

module L = Ldd.Make (struct
  type t = string

  let compare = String.compare

  let to_string x = x
end)

let leq a b = List.is_empty (L.leq_with_reason a b)

let equiv a b = leq a b && leq b a

let rigid name = L.node_of_var (L.rigid name)

let raises f =
  match f () with
  | () -> "no error"
  | exception Invalid_argument msg -> "Invalid_argument " ^ msg

let immutable_data = L.const Axis_lattice.immutable_data

let () =
  (* Rigid variables' ids are hashes of their names; these two names have the
     same id. *)
  let x = rigid "v418" and y = rigid "v630" in
  Printf.printf "colliding names: same variable when named again: %b\n"
    (equiv x (rigid "v418") && equiv y (rigid "v630"));
  Printf.printf "colliding names: x <= y: %b, y <= x: %b\n" (leq x y) (leq y x);
  Printf.printf "colliding names: x meet y <= x: %b, x <= x join y: %b\n"
    (leq (L.meet x y) x)
    (leq x (L.join x y))

let () =
  (* [a] is older than [b], so in [a meet b], [b] occurs below [a]; solving [b]
     after building the term still substitutes it. *)
  let a = L.new_var () in
  let b = L.new_var () in
  let term = L.meet (L.node_of_var a) (L.node_of_var b) in
  L.solve_lfp b immutable_data;
  Printf.printf "a meet b, after b := immutable_data: equal to %s\n"
    (if equiv term (L.meet (L.node_of_var a) immutable_data)
     then "a meet immutable_data"
     else "something else")

let () =
  let solved = L.new_var () in
  L.solve_lfp solved L.bot;
  Printf.printf "least fixpoint of a rigid variable: %s\n"
    (raises (fun () -> L.solve_lfp (L.rigid "r") L.bot));
  Printf.printf "least fixpoint of a solved variable: %s\n"
    (raises (fun () -> L.solve_lfp solved L.bot));
  Printf.printf "greatest fixpoint of a rigid variable: %s\n"
    (raises (fun () ->
         L.enqueue_gfp (L.rigid "r") L.bot;
         L.solve_pending ()));
  Printf.printf "greatest fixpoint of a solved variable: %s\n"
    (raises (fun () ->
         L.enqueue_gfp solved L.bot;
         L.solve_pending ()))

let () =
  (* [map_rigid] requires the variables of the term to stay unsolved while it
     maps it: here mapping [r] solves [w], which occurs in the term. *)
  let u = L.new_var () in
  let w = L.new_var () in
  let term = L.join (L.meet (L.node_of_var u) (L.node_of_var w)) (rigid "r") in
  let solved_w = ref false in
  Printf.printf "map_rigid solving a variable of the term: %s\n"
    (raises (fun () ->
         ignore
           (L.map_rigid
              (fun name ->
                if not !solved_w
                then (
                  solved_w := true;
                  L.solve_lfp w L.bot);
                rigid name)
              term)))
