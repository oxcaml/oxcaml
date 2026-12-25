(* TEST
 flambda2;
 {
   native;
 }{
   jsir;
 }{
   ocamlopt_flags = "-O3";
   jsir-wasm;
 }{
   ocamlopt_flags = "-O3 -link-jsir";
   jsir-wasm;
 }{
   ocamlopt_flags = "-O3 -inline 2000 -flambda2-inline-max-depth 5 \
     -flambda2-reaper";
   jsir-wasm;
 }
*)

(* Test static sets of closures under Flambda inlining: mutually recursive
   groups of closures and blocks, direct-only and dead closures, lifted
   closures, and module blocks. *)

let[@inline never] opaque x = Sys.opaque_identity x

type t =
  { name : string;
    f : int -> int;
    next : t option
  }

type fn =
  | Fn of (int -> fn list)
  | Val of int

(* Toplevel [let rec] mixing mutually recursive functions and record blocks. *)
let rec f x = if x = 0 then r1.name else g (x - 1)

and g x = if x = 0 then r2.name else f (x - 1)

and r1 = { name = "r1"; f = h; next = Some r2 }

and r2 = { name = "r2"; f = (fun x -> x + 1); next = Some r1 }

and h x = x * 2

let () =
  Printf.printf "rec static: %s %s %d %d %s\n" (f 3) (g 3) (r1.f 5) (r2.f 5)
    (match r1.next with
    | Some { next = Some r; _ } -> r.name
    | Some { next = None; _ } | None -> "none")

(* Static array of closures referenced by those closures. *)
let rec table = [| a0; a1; a2 |]

and a0 x = if x <= 0 then 0 else table.(1) (x - 1) + 1

and a1 x = if x <= 0 then 0 else table.(2) (x - 1) + 10

and a2 x = if x <= 0 then 0 else table.(0) (x - 1) + 100

let () =
  Printf.printf "table: %d %d %d\n" (a0 5) (table.(1) 4) ((opaque table).(2) 3)

(* Cyclic list containing a closure, and a closure returning its enclosing
   list. *)
let rec cyc = Fn (fun n -> if n = 0 then cyc else [Val n]) :: cyc

let rec self () = [Fn (fun _ -> self ())]

let () =
  (match cyc with
  | Fn k :: rest -> (
    match k 0, k 5 with
    | c, [Val b] -> Printf.printf "cyclic: %d %b %b\n" b (c == cyc) (rest == cyc)
    | _ -> print_endline "unexpected")
  | _ -> print_endline "unexpected");
  match self () with
  | [Fn k] -> (
    match k 0 with
    | [Fn _] -> print_endline "self: ok"
    | _ -> print_endline "unexpected")
  | _ -> print_endline "unexpected"

(* Static set mixing direct-only, escaping, and never-called function slots. *)
let rec only_direct x = if x = 0 then 0 else escaping (x - 1) + 1

and escaping x = if x = 0 then 0 else only_direct (x - 1) + 2

and never_called x = only_direct x + escaping x

and never_called_escaping x = never_called x

let keep = opaque [escaping; never_called_escaping]

let () =
  Printf.printf "static set: %d %d %d\n" (only_direct 5) (escaping 5)
    (List.length keep)

(* Dynamic set mixing direct-only, escaping, and never-called closures. *)
let[@inline never] dynamic k =
  let[@inline never] only_direct x = x + k in
  let[@inline never] never_called x = x - k in
  let[@inline never] escaping x = only_direct x * 2 in
  let (_ : int -> int) = opaque never_called in
  only_direct 1, escaping

let () =
  let a, f = dynamic 5 in
  Printf.printf "dynamic: %d %d\n" a (f 1)

(* Static closure stored and compared by physical equality without being
   called. *)
let[@inline never] never_called_static x = x + 1

let () =
  let l = opaque [never_called_static; never_called_static] in
  Printf.printf "physical equality: %b %b\n"
    (List.hd l == never_called_static)
    (List.hd l == List.nth l 1)

(* Closures allocated inside a toplevel conditional and a toplevel loop. *)
let chosen = if opaque true then fun x -> x + 1 else fun x -> x + 2

let fns =
  let l = ref [] in
  for i = 1 to 3 do
    l := (fun x -> x + i) :: !l
  done;
  !l

let () =
  Printf.printf "toplevel: %d %s\n" (chosen 1)
    (String.concat "," (List.map (fun f -> string_of_int (f 10)) fns))

(* Closed local function lifted to static, sharing one code across inline
   sites. *)
let[@inline always] closed_local () =
  let[@inline never] f x = x + 1 in
  f

let () =
  let f1 = closed_local () in
  let f2 = closed_local () in
  Printf.printf "lifted: %d %d\n" (f1 1) ((opaque f2) 2)

(* Static closures referencing a recursive list symbol defined after them. *)
let rec uses_block () = List.length block

and block = [uses_block; uses_block2]

and uses_block2 () = List.length block + 1

let () =
  Printf.printf "static value slots: %d %d %d\n" (uses_block ())
    (uses_block2 ())
    (List.fold_left (fun acc f -> acc + f ()) 0 block)

(* Inlined function referencing a runtime-initialised toplevel [Hashtbl]
   symbol. *)
let table2 = Hashtbl.create 8

let () = Hashtbl.add table2 "a" 1

let[@inline always] lookup k = try Hashtbl.find table2 k with Not_found -> 0

let lookup_twice k = lookup k + lookup (k ^ "")

let () = Printf.printf "toplevel state: %d %d\n" (lookup_twice "a") (lookup "b")

(* Static module blocks of closures with [include] and signature coercion. *)
module M = struct
  let a x = x + 1

  let b x = a x * 2

  let rec c x = if x = 0 then 0 else d (x - 1)

  and d x = if x = 0 then 1 else c (x - 1)
end

module N : sig
  val b : int -> int

  val d : int -> int
end = struct
  include M

  let d x = d x + b x
end

let () = Printf.printf "modules: %d %d %d\n" (M.b 1) (N.b 2) (N.d 3)
