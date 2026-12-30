(* TEST
 { bytecode; }
 { native; }
*)

(* Test multi-word unboxed tuple returns from effect primitives:
   with_stack, with_stack_preemptible, continue, discontinue,
   discontinue_with_backtrace, and reperform. *)

type ('a, 'b : any) cont
type last_fiber

type _ eff =
  | Yield : int -> int eff
  | Outer : string -> string eff

external perform : 'a eff -> 'a = "%perform"
external box_float : float# -> float = "%box_float"
external box_int64 : int64_u -> int64 = "%box_int64"

(* 3-scannable-word unboxed tuple return, matching the Handled_effect shape. *)
type step3 = #(int * Obj.t * Obj.t)

external with_stack3
  :  ('a -> step3)
  -> (exn -> step3)
  -> ('x eff -> ('x, step3) cont -> last_fiber -> step3)
  -> ('c -> 'a)
  -> 'c
  -> step3
  = "%with_stack"

external with_stack_preemptible3
  :  ('a -> step3)
  -> (exn -> step3)
  -> ('x eff -> ('x, step3) cont -> last_fiber -> step3)
  -> (unit -> int) or_null
  -> ('c -> 'a)
  -> 'c
  -> step3
  = "%with_stack_preemptible"

external continue3 : ('a, step3) cont -> 'a -> step3 = "%continue"
external discontinue3 : ('a, step3) cont -> exn -> step3 = "%discontinue"
external discontinue_with_backtrace3
  :  ('a, step3) cont
  -> exn
  -> Printexc.raw_backtrace
  -> step3
  = "%discontinue_with_backtrace"
external reperform3
  :  'a eff
  -> ('a, step3) cont
  -> last_fiber
  -> step3
  = "%reperform"

(* Status tags for step3: 0 = Value, 1 = Exception, 2 = Effect *)
let valc3 (x : 'a) : step3 = #(0, Obj.repr x, Obj.repr ())
let exnc3 (e : exn) : step3 = #(1, Obj.repr e, Obj.repr ())

let test_basic_3word () =
  let effc : type x. x eff -> (x, step3) cont -> last_fiber -> step3 =
    fun e k _lf -> #(2, Obj.repr e, Obj.repr k)
  in
  let rec loop #(status, payload, k_obj) =
    match status with
    | 0 -> Printf.printf "basic value: %d\n" (Obj.obj payload : int)
    | 1 -> Printf.printf "basic exn: %s\n" (Printexc.to_string (Obj.obj payload))
    | 2 ->
      let e : int eff = Obj.obj payload in
      let k : (int, step3) cont = Obj.obj k_obj in
      (match e with
       | Yield n ->
         Gc.minor ();
         loop (continue3 k (n * 10)))
    | _ -> assert false
  in
  loop
    (with_stack3 valc3 exnc3 effc
       (fun x ->
         let a = perform (Yield x) in
         let b = perform (Yield (a + 1)) in
         b + 2)
       3)

(* Deliberately curried effc to exercise caml_apply3_RVVV slow path. *)
let[@inline never] make_curried_effc tag =
  fun (type x) (e : x eff) ->
    let _local = Sys.opaque_identity (ref tag) in
    fun (k : (x, step3) cont) ->
      let _local2 = Sys.opaque_identity (ref (tag + 1)) in
      fun (_lf : last_fiber) ->
        #(2, Obj.repr (tag, e), Obj.repr k)

let test_curried_effc () =
  let effc = Sys.opaque_identity (make_curried_effc 77) in
  let rec loop #(status, payload, k_obj) =
    match status with
    | 0 -> Printf.printf "curried value: %d\n" (Obj.obj payload : int)
    | 2 ->
      let tag, (e : int eff) = Obj.obj payload in
      let k : (int, step3) cont = Obj.obj k_obj in
      (match e with
       | Yield n ->
         Gc.full_major ();
         loop (continue3 k (n + tag)))
    | _ -> assert false
  in
  loop
    (with_stack3 valc3 exnc3 effc
       (fun () ->
         let a = perform (Yield 10) in
         let b = perform (Yield a) in
         b)
       ())

(* Discontinue and discontinue_with_backtrace returning 3-word tuple. *)
exception Boom of string

let test_discontinue () =
  let effc : type x. x eff -> (x, step3) cont -> last_fiber -> step3 =
    fun e k _lf -> #(2, Obj.repr e, Obj.repr k)
  in
  let #(s1, _p1, k1) =
    with_stack3 valc3 exnc3 effc (fun () -> perform (Yield 1)) ()
  in
  assert (s1 = 2);
  let #(s2, p2, _) = discontinue3 (Obj.obj k1) (Boom "disc") in
  assert (s2 = 1);
  Printf.printf "discontinue: %s\n" (Printexc.to_string (Obj.obj p2));
  let #(s3, _p3, k3) =
    with_stack3 valc3 exnc3 effc (fun () -> perform (Yield 2)) ()
  in
  assert (s3 = 2);
  let bt = Printexc.get_callstack 2 in
  let #(s4, p4, _) = discontinue_with_backtrace3 (Obj.obj k3) (Boom "disc_bt") bt in
  assert (s4 = 1);
  Printf.printf "discontinue_bt: %s\n" (Printexc.to_string (Obj.obj p4))

(* Reperform across nested multi-word handlers. *)
let test_reperform () =
  let inner_effc : type x. x eff -> (x, step3) cont -> last_fiber -> step3 =
    fun e k lf ->
      match e with
      | Yield _ -> #(2, Obj.repr e, Obj.repr k)
      | Outer _ -> reperform3 e k lf
  in
  let outer_effc : type x. x eff -> (x, step3) cont -> last_fiber -> step3 =
    fun e k _lf -> #(2, Obj.repr e, Obj.repr k)
  in
  let run_inner () =
    let rec loop #(status, payload, k_obj) =
      match status with
      | 0 -> (Obj.obj payload : string)
      | 2 ->
        let e : int eff = Obj.obj payload in
        let k : (int, step3) cont = Obj.obj k_obj in
        (match e with
         | Yield n -> loop (continue3 k (n + 1)))
      | _ -> assert false
    in
    loop
      (with_stack3 valc3 exnc3 inner_effc
         (fun () ->
           let n = perform (Yield 4) in
           let s = perform (Outer (Printf.sprintf "n=%d" n)) in
           s ^ "!")
         ())
  in
  let rec outer_loop #(status, payload, k_obj) =
    match status with
    | 0 -> Printf.printf "reperform: %s\n" (Obj.obj payload : string)
    | 2 ->
      let e : string eff = Obj.obj payload in
      let k : (string, step3) cont = Obj.obj k_obj in
      (match e with
       | Outer s -> outer_loop (continue3 k ("<" ^ s ^ ">")))
    | _ -> assert false
  in
  outer_loop (with_stack3 valc3 exnc3 outer_effc run_inner ())

(* Preemptible stack with multi-word return. *)
let test_preemptible () =
  let effc : type x. x eff -> (x, step3) cont -> last_fiber -> step3 =
    fun e k _lf -> #(2, Obj.repr e, Obj.repr k)
  in
  let #(s1, p1, k1) =
    with_stack_preemptible3 valc3 exnc3 effc Null
      (fun x -> perform (Yield x) + 1)
      5
  in
  assert (s1 = 2);
  let (Yield n : int eff) = Obj.obj p1 in
  let #(s2, p2, _) = continue3 (Obj.obj k1) (n * 2) in
  assert (s2 = 0);
  Printf.printf "preemptible: %d\n" (Obj.obj p2 : int)

(* Mixed unboxed scalar and scannable return: #(int * float# * int64_u * Obj.t). *)
type mixed_step = #(int * float# * int64_u * Obj.t)

external with_stack_mixed
  :  ('a -> mixed_step)
  -> (exn -> mixed_step)
  -> ('x eff -> ('x, mixed_step) cont -> last_fiber -> mixed_step)
  -> ('c -> 'a)
  -> 'c
  -> mixed_step
  = "%with_stack"

external continue_mixed
  :  ('a, mixed_step) cont
  -> 'a
  -> mixed_step
  = "%continue"

let test_mixed_scalars () =
  let valc (x : int) : mixed_step = #(0, #3.5, #42L, Obj.repr x) in
  let exnc (e : exn) : mixed_step = #(1, #0.0, #0L, Obj.repr e) in
  let[@inline never] make_effc () =
    fun (type x) (e : x eff) ->
      fun (k : (x, mixed_step) cont) ->
        fun (_lf : last_fiber) ->
          match e with
          | Yield n -> #(2, #1.25, #99L, Obj.repr (n, k))
          | Outer _ -> assert false
  in
  let #(s1, f1, i1, p1) =
    with_stack_mixed valc exnc (Sys.opaque_identity (make_effc ()))
      (fun () -> perform (Yield 8) + 2)
      ()
  in
  assert (s1 = 2);
  let n, (k : (int, mixed_step) cont) = Obj.obj p1 in
  Gc.full_major ();
  let #(s2, f2, i2, p2) = continue_mixed k (n + 10) in
  assert (s2 = 0);
  Printf.printf "mixed: f1=%.2f i1=%Ld f2=%.2f i2=%Ld v=%d\n"
    (box_float f1) (box_int64 i1)
    (box_float f2) (box_int64 i2)
    (Obj.obj p2 : int)

(* Stdlib.Effect.Shallow handler update resets the apply entry point for a
   3-argument non-handled effc (direct entry when exact arity, else
   caml_apply3). *)
let[@alert "-unsafe_effects"] test_shallow_update () =
  let open Effect in
  let open Effect.Shallow in
  let module M = struct type _ Effect.t += Ping : int Effect.t end in
  let k = fiber (fun () -> perform M.Ping + perform M.Ping) in
  let rec loop : type a. (a, int) continuation -> a -> unit =
    fun k v ->
      continue_with k v
        { retc = (fun x -> Printf.printf "shallow: %d\n" x);
          exnc = raise;
          effc = fun (type b) (e : b Effect.t) ->
            match e with
            | M.Ping -> Some (fun (k : (b, _) continuation) -> loop k 21)
            | _ -> None }
  in
  loop k ()

let () =
  test_basic_3word ();
  test_curried_effc ();
  test_discontinue ();
  test_reperform ();
  test_preemptible ();
  test_mixed_scalars ();
  test_shallow_update ()
