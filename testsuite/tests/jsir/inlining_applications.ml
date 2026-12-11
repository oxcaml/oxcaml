(* TEST
 include stdlib_upstream_compatible;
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

(* Test calling conventions for closures produced by inlining: partial and
   over-applications, tupled and optional arguments, high-arity functions,
   and unboxed or void parameters and results. *)

let[@inline never] opaque x = Sys.opaque_identity x

(* Partial applications of inlined closures, with known and unknown callees. *)
let[@inline always] make3 k =
  let[@inline never] f a b c = k + a + (10 * b) + (100 * c) in
  f

let () =
  let f = make3 1000 in
  let p1 = f 1 in
  let p2 = p1 2 in
  let q1 = (opaque f) 1 in
  let q2 = (opaque q1) 2 in
  let r = (make3 (opaque 2000)) 1 2 in
  Printf.printf "partial: %d %d %d %d %d %d\n" (p2 3) (p1 2 3) (q2 3)
    (q1 2 3) (r 3)
    (List.fold_left (fun acc g -> acc + g 3) 0 [p2; q2; r; f 4 5])

(* Over-applications returning nested closures. *)
let[@inline always] make_curried k =
  let[@inline never] f a =
    let[@inline never] g b c =
      let[@inline never] h d = k + a + b + c + d in
      h
    in
    g
  in
  f

let () =
  let f = make_curried 1000 in
  let f' = opaque (make_curried (opaque 2000)) in
  Printf.printf "over: %d %d %d %d\n" (f 1 2 3 4) (f' 1 2 3 4)
    ((f 1) 2 3 4)
    ((f' 1 2) 3 4)

(* Tupled functions called directly, indirectly, and partially applied. *)
let[@inline always] make_tupled k =
  let[@inline never] f (a, b) = k + a + b in
  let[@inline never] g (a, b, c) (d, e) = k + a + b + c + d + e in
  f, g

let () =
  let f, g = make_tupled 100 in
  let f', g' = make_tupled (opaque 200) in
  let t = opaque (1, 2) in
  let u = opaque (1, 2, 3) in
  Printf.printf "tupled: %d %d %d %d %d %d %d\n" (f (1, 2)) (f t)
    (g (1, 2, 3) (4, 5))
    (g u t) (f' t)
    (g' u (4, 5))
    (List.fold_left (fun acc h -> acc + h t) 0 [f; f'; g u; opaque f])

let[@inline always] make_opt k =
  let[@inline never] f ?(a = 1) ?b ~c d =
    k + a + (match b with None -> 0 | Some b -> b) + c + d
  in
  f

let () =
  let f = make_opt 1000 in
  let f' = make_opt (opaque 2000) in
  let g = f ~c:10 in
  let h = f' ~a:5 ~c:10 in
  Printf.printf "optional: %d %d %d %d %d %d\n" (f ~c:1 2)
    (f ~a:10 ~b:20 ~c:1 2)
    (f' ?b:(opaque (Some 3)) ~c:1 2)
    (g 1) (h 1)
    (List.fold_left ( + ) 0 (List.map (fun x -> f' ~c:x x) [1; 2; 3]))

(* High-arity function (20 parameters), exceeding fast-path apply stubs. *)
let[@inline always] make_many k =
  let[@inline never] f a b c d e f g h i j k' l m n o p q r s t =
    k + a + b + c + d + e + f + g + h + i + j + k' + l + m + n + o + p + q + r
    + s + t
  in
  f

let () =
  let f = make_many 1000 in
  let f' = opaque (make_many (opaque 2000)) in
  let p = f 1 2 3 4 5 6 7 8 9 10 in
  let p' = f' 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 in
  Printf.printf "many: %d %d %d %d\n"
    (f 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 17 18 19 20)
    (f' 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 17 18 19 20)
    (p 11 12 13 14 15 16 17 18 19 20)
    (p' 16 17 18 19 20)

(* Unboxed scalar parameters and results with partial application. *)
module F = Stdlib_upstream_compatible.Float_u
module I64 = Stdlib_upstream_compatible.Int64_u

let[@inline always] make_unboxed (k : float#) =
  let[@inline never] f (a : float#) (b : int64_u) (c : int) (d : float) : float#
      =
    F.add k
      (F.add a
         (F.of_float (Int64.to_float (I64.to_int64 b) +. float_of_int c +. d)))
  in
  f

let () =
  let f = make_unboxed #1000. in
  let f' = opaque (make_unboxed (F.of_float (opaque 2000.))) in
  let p = f #1. #2L in
  let p' = f' #1. in
  Printf.printf "unboxed params: %.1f %.1f %.1f %.1f\n"
    (F.to_float (f #1. #2L 3 4.))
    (F.to_float (f' #1. #2L 3 4.))
    (F.to_float (p 3 4.))
    (F.to_float (p' #2L 3 4.))

(* Nested unboxed products as parameters and results, including partial
   calls. *)
let[@inline always] make_products k =
  let[@inline never] f (#(a, b) : #(int * int)) (c : int)
      (#(d, #(e, g)) : #(int * #(int * float#))) : #(int * float#) =
    #(k + a + b + c + d + e, g)
  in
  f

let () =
  let f = make_products 1000 in
  let f' = opaque (make_products (opaque 2000)) in
  let p = f #(1, 2) in
  let p' = f' #(1, 2) 3 in
  let #(a, x) = f #(1, 2) 3 #(4, #(5, #6.)) in
  let #(b, y) = f' #(1, 2) 3 #(4, #(5, #6.)) in
  let #(c, z) = p 3 #(4, #(5, #7.)) in
  let #(d, t) = p' #(4, #(5, #8.)) in
  Printf.printf "product params: %d %.1f %d %.1f %d %.1f %d %.1f\n" a
    (F.to_float x) b (F.to_float y) c (F.to_float z) d (F.to_float t)

(* Boxed [float] and [int64] parameters and results. *)
let[@inline never] unboxed_attr (x : float) (y : int64) =
  x +. Int64.to_float y, y

let[@inline always] make_boxed k =
  let[@inline never] f (x : float) (y : float) : float = k +. x +. y in
  f

let () =
  let a, b = unboxed_attr 1.5 2L in
  let f = make_boxed 100. in
  let g = (opaque (make_boxed (opaque 200.))) 1. in
  Printf.printf "boxed: %.1f %Ld %.1f %.1f\n" a b (f 1. 2.) (g 2.)

(* Partial and over-applications of functions produced by an inlined functor. *)
module [@inline always] Make (X : sig
  val k : int
end) =
struct
  let f a b = X.k + a + b

  let[@inline never] g a = f (a + 1)

  let h a b c = g a b + c
end

module M1 = Make (struct
  let k = 1000
end)

module M2 = Make (struct
  let k = opaque 2000
end)

let () =
  Printf.printf "functor apply: %d %d %d %d %d %d\n" (M1.f 1 2) (M1.g 1 2)
    (M1.h 1 2 3)
    ((opaque M2.f) 1 2)
    (M2.g 1 2)
    ((M2.h 1) 2 3)

(* Self-referential closure passed to and called by its own code. *)
type self = Self of (self -> int -> int)

let[@inline always] self_apply k =
  let[@inline never] f (Self g as s) n = if n = 0 then k else g s (n - 1) in
  fun n -> f (Self f) n

let () =
  Printf.printf "self apply: %d %d\n" ((self_apply 5) 10)
    ((self_apply (opaque 6)) 3)

(* Unit-parameter and argument-ignoring functions. *)
let[@inline always] make_thunks k =
  let[@inline never] t () = k in
  let[@inline never] u () () = k + 1 in
  let[@inline never] v _ _ _ = k + 2 in
  t, u, v

let () =
  let t, u, v = make_thunks 10 in
  let t', u', v' = make_thunks (opaque 20) in
  Printf.printf "thunks: %d %d %d %d %d %d %d\n" (t ()) (u () ()) (v 1 2 3)
    (t' ()) ((u' ()) ()) ((opaque v') 4 5 6)
    ((v' 1) 2 3)

(* Void parameters are erased in JSIR, reducing code arity, possibly to 0. *)

(* Arity-0 closures (all parameters void), alone and in a multi-function set. *)
let[@inline always] make k =
  let[@inline never] f (_ : unit#) = k + 1 in
  let rec g (_ : unit#) (_ : unit#) = h 1 #()
  and h x (_ : unit#) = if x > 10 then x + k else i #() (x * 2)
  and i (_ : unit#) x = h (x + 1) #()
  and j (_ : unit#) : unit# =
    print_string "j ";
    #()
  in
  f, g, h, i, j

let () =
  let f, g, h, i, j = make 100 in
  let f', g', h', i', j' = make (opaque 200) in
  let #() = j #() in
  let #() = (opaque j') #() in
  Printf.printf "void: %d %d %d %d %d %d %d %d\n" (f #()) (g #() #()) (h 1 #())
    (i #() 1) (f' #())
    ((opaque g') #() #())
    ((opaque h') 1 #())
    ((opaque i') #() 1)

(* Partial applications mixing void and non-void parameters. *)
let[@inline always] make3 k =
  let[@inline never] f (_ : unit#) a (_ : unit#) b = k + a + b in
  f

let () =
  let f = make3 100 in
  let f' = opaque (make3 (opaque 200)) in
  let p = f #() 1 in
  let p' = f' #() in
  let q = p #() in
  let q' = p' 1 #() in
  Printf.printf "void partial: %d %d %d %d\n" (f #() 1 #() 2) (f' #() 1 #() 2)
    (q 2) (q' 2)

(* Void values captured in value slots and returned from closures. *)
let[@inline always] capture_void (v : unit#) k =
  let[@inline never] get () : unit# = v in
  let[@inline never] use () =
    let #() = get () in
    k
  in
  use

let () =
  let u = capture_void #() 5 in
  let u' = capture_void #() (opaque 6) in
  Printf.printf "void slots: %d %d\n" (u ()) (u' ())

(* Unboxed products containing [unit#] in parameters, results, and value
   slots. *)
let[@inline always] void_products (p : #(int * unit# * int)) =
  let[@inline never] f (q : #(unit# * int)) : #(int * unit# * int) =
    let #(a, u, b) = p in
    let #(_, c) = q in
    #(a + c, u, b + c)
  in
  f

let () =
  let f = void_products #(1, #(), 2) in
  let f' = opaque (void_products #(opaque 10, #(), opaque 20)) in
  let #(a, #(), b) = f #(#(), 5) in
  let #(c, #(), d) = f' #(#(), 5) in
  Printf.printf "void products: %d %d %d %d\n" a b c d
