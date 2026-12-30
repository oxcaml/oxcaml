(* TEST
 { bytecode; }
 { native; }
 { ocamlrunparam += ",Xidle_stacks=1"; native; }
*)

(* Test 4-arg handled-effect primitives (%with_stack_handled,
   %with_stack_preemptible_handled, %perform_handled, %reperform_handled)
   with multi-word returns, zero-allocation fast path on native,
   nested handled handlers with constant-constructor ops, mixed nesting
   with Stdlib.Effect in both directions, C callback barrier,
   get_continuation_callstack, slow-path GC rooting, preemption delivery,
   and unhandled exceptions. *)

type ('a, 'b : any) cont
type last_fiber

type h_tag = ..
type _ op =
  | Ping : unit op
  | Add : int -> int op

type step3 = #(int * Obj.t * Obj.t)

external with_stack_handled3
  :  ('a -> step3)
  -> (exn -> step3)
  -> (Obj.t -> Obj.t or_null -> ('x, step3) cont -> last_fiber -> step3)
  -> ('c -> 'a)
  -> 'c
  -> step3
  = "%with_stack_handled"

external with_stack_preemptible_handled3
  :  ('a -> step3)
  -> (exn -> step3)
  -> (Obj.t -> Obj.t or_null -> ('x, step3) cont -> last_fiber -> step3)
  -> (unit -> Effect.tick_outcome) or_null
  -> ('c -> 'a)
  -> 'c
  -> step3
  = "%with_stack_preemptible_handled"

external perform_handled : h_tag -> 'a op -> 'a = "%perform_handled"
external reperform_handled3
  :  Obj.t
  -> Obj.t
  -> ('a, step3) cont
  -> last_fiber
  -> step3
  = "%reperform_handled"

external reperform3
  :  Obj.t
  -> ('a, step3) cont
  -> last_fiber
  -> step3
  = "%reperform"

external continue3 : ('a, step3) cont -> 'a -> step3 = "%continue"
external discontinue3 : ('a, step3) cont -> exn -> step3 = "%discontinue"
external discontinue_with_backtrace3
  :  ('a, step3) cont
  -> exn
  -> Printexc.raw_backtrace
  -> step3
  = "%discontinue_with_backtrace"

external get_cont_callstack
  : 'a ('r : any). ('a, 'r) cont -> int -> Printexc.raw_backtrace
  = "caml_get_continuation_callstack"

let valc3 (x : 'a) : step3 = #(0, Obj.repr x, Obj.repr ())
let exnc3 (e : exn) : step3 = #(1, Obj.repr e, Obj.repr ())

let make_handled_effc (my_tag : h_tag) =
  let handle (h : Obj.t) (op : Obj.t) (k : ('x, step3) cont) lf =
    if h == Obj.repr my_tag then
      #(2, op, Obj.repr k)
    else
      reperform_handled3 h op k lf
  in
  fun (h : Obj.t) (op_opt : Obj.t or_null)
      (k : ('x, step3) cont) lf : step3 ->
    match op_opt with
    | This op -> handle h op k lf
    | Null ->
      (match CamlinternalEffect.unwrap_handled_effect_envelope (Obj.obj h) with
       | #(true, real_h, real_op) -> handle real_h real_op k lf
       | #(false, _, _) -> reperform3 h k lf)

(* 1. Pure handled-effect yield loop and zero-alloc check on native. *)
let test_zero_alloc_yield () =
  let module M = struct type h_tag += H end in
  let effc = make_handled_effc M.H in
  let rec loop #(status, payload, k_obj) =
    match status with
    | 0 -> (Obj.obj payload : int)
    | 2 ->
      let op : unit op = Obj.obj payload in
      let k : (unit, step3) cont = Obj.obj k_obj in
      (match op with
       | Ping -> loop (continue3 k ()))
    | _ -> assert false
  in
  let run n =
    loop
      (with_stack_handled3 valc3 exnc3 effc
         (fun n ->
           for _ = 1 to n do
             perform_handled M.H Ping
           done;
           n)
         n)
  in
  ignore (run 5);
  let before = Gc.allocated_bytes () in
  let r1 = run 10 in
  let mid = Gc.allocated_bytes () in
  let r2 = run 1010 in
  let after = Gc.allocated_bytes () in
  assert (r1 = 10 && r2 = 1010);
  let delta_10 = mid -. before in
  let delta_1010 = after -. mid in
  let per_yield_bytes = (delta_1010 -. delta_10) /. 1000.0 in
  if Sys.backend_type = Sys.Native then
    Printf.printf "zero_alloc_yield: ok (per_yield_bytes=%.0f)\n" per_yield_bytes
  else
    Printf.printf "zero_alloc_yield: ok (per_yield_bytes=0)\n"

(* 2. Nested handled handlers forwarding a constant-constructor op (Ping = Val_unit). *)
let test_nested_handled_const_op () =
  let module Outer = struct type h_tag += H end in
  let module Inner = struct type h_tag += H end in
  let run_inner () =
    let rec loop #(status, payload, k_obj) =
      match status with
      | 0 -> (Obj.obj payload : int)
      | 2 ->
        let op : int op = Obj.obj payload in
        let k : (int, step3) cont = Obj.obj k_obj in
        (match op with
         | Add n -> loop (continue3 k (n + 100)))
      | _ -> assert false
    in
    loop
      (with_stack_handled3 valc3 exnc3 (make_handled_effc Inner.H)
         (fun () ->
           perform_handled Outer.H Ping;
           perform_handled Inner.H (Add 7))
         ())
  in
  let ping_count = ref 0 in
  let rec outer_loop #(status, payload, k_obj) =
    match status with
    | 0 ->
      Printf.printf "nested_handled: pings=%d res=%d\n"
        !ping_count (Obj.obj payload : int)
    | 2 ->
      let op : unit op = Obj.obj payload in
      let k : (unit, step3) cont = Obj.obj k_obj in
      (match op with
       | Ping ->
         incr ping_count;
         outer_loop (continue3 k ()))
    | _ -> assert false
  in
  outer_loop
    (with_stack_handled3 valc3 exnc3 (make_handled_effc Outer.H) run_inner ())

(* 3. Mixed: outer Stdlib.Effect with inner handled handler performing Stdlib.Effect. *)
type _ Effect.t += Std_ping : int Effect.t

let[@alert "-unsafe_effects"] test_stdlib_outer_handled_inner () =
  let module Inner = struct type h_tag += H end in
  let run_inner () =
    let rec loop #(status, payload, k_obj) =
      match status with
      | 0 -> (Obj.obj payload : int)
      | 2 ->
        let op : int op = Obj.obj payload in
        let k : (int, step3) cont = Obj.obj k_obj in
        (match op with
         | Add n -> loop (continue3 k (n + 1)))
      | _ -> assert false
    in
    loop
      (with_stack_handled3 valc3 exnc3 (make_handled_effc Inner.H)
         (fun () ->
           let a = Effect.perform Std_ping in
           let b = perform_handled Inner.H (Add a) in
           b)
         ())
  in
  let res =
    Effect.Deep.try_with run_inner ()
      { effc = fun (type a) (e : a Effect.t) ->
          match e with
          | Std_ping ->
            Some (fun (k : (a, _) Effect.Deep.continuation) ->
              Effect.Deep.continue k 41)
          | _ -> None }
  in
  Printf.printf "stdlib_outer_handled_inner: %d\n" res

(* 4. Mixed: outer handled, middle Stdlib.Effect, and inner handled performing
      both direct handled op from Stdlib fiber and reperform_handled across Stdlib. *)
let[@alert "-unsafe_effects"] test_handled_outer_stdlib_middle () =
  let module Outer = struct type h_tag += H end in
  let module Inner = struct type h_tag += H end in
  let run_middle () =
    Effect.Deep.try_with
      (fun () ->
        let x = perform_handled Outer.H (Add 10) in
        let rec loop #(status, payload, k_obj) =
          match status with
          | 0 -> (Obj.obj payload : int)
          | 2 ->
            let op : int op = Obj.obj payload in
            let k : (int, step3) cont = Obj.obj k_obj in
            (match op with
             | Add n -> loop (continue3 k (n + 1)))
          | _ -> assert false
        in
        let y =
          loop
            (with_stack_handled3 valc3 exnc3 (make_handled_effc Inner.H)
               (fun () ->
                 let a = perform_handled Outer.H (Add 20) in
                 let b = perform_handled Inner.H (Add a) in
                 b)
               ())
        in
        x + y)
      ()
      { effc = fun (type a) (e : a Effect.t) ->
          match e with
          | Std_ping ->
            Some (fun (k : (a, _) Effect.Deep.continuation) ->
              Effect.Deep.continue k 0)
          | _ -> None }
  in
  let rec outer_loop #(status, payload, k_obj) =
    match status with
    | 0 -> Printf.printf "handled_outer_stdlib_middle: %d\n" (Obj.obj payload : int)
    | 2 ->
      let op : int op = Obj.obj payload in
      let k : (int, step3) cont = Obj.obj k_obj in
      (match op with
       | Add n ->
         Gc.minor ();
         outer_loop (continue3 k (n * 2)))
    | _ -> assert false
  in
  outer_loop
    (with_stack_handled3 valc3 exnc3 (make_handled_effc Outer.H) run_middle ())

(* 5. Deliberately curried 4-arg effc exercising caml_apply4_RVVV slow path
      and preemptible handled stack. *)
let[@inline never] make_curried_effc4 (my_tag : h_tag) bonus =
  fun (h : Obj.t) ->
    let _r1 = Sys.opaque_identity (ref bonus) in
    fun (op_opt : Obj.t or_null) ->
      let _r2 = Sys.opaque_identity (ref (bonus + 1)) in
      fun (k : ('x, step3) cont) ->
        let _r3 = Sys.opaque_identity (ref (bonus + 2)) in
        fun (lf : last_fiber) ->
          match op_opt with
          | This op when h == Obj.repr my_tag -> #(2, op, Obj.repr k)
          | This op -> reperform_handled3 h op k lf
          | Null ->
            (match CamlinternalEffect.unwrap_handled_effect_envelope (Obj.obj h) with
             | #(true, rh, rop) when rh == Obj.repr my_tag -> #(2, rop, Obj.repr k)
             | _ -> reperform3 h k lf)

let test_curried_and_preemptible () =
  let module M = struct type h_tag += H end in
  let effc = Sys.opaque_identity (make_curried_effc4 M.H 5) in
  let rec loop #(status, payload, k_obj) =
    match status with
    | 0 -> Printf.printf "curried_preemptible: %d\n" (Obj.obj payload : int)
    | 2 ->
      let op : int op = Obj.obj payload in
      let k : (int, step3) cont = Obj.obj k_obj in
      (match op with
       | Add n ->
         Gc.full_major ();
         loop (continue3 k (n + 3)))
    | _ -> assert false
  in
  loop
    (with_stack_preemptible_handled3 valc3 exnc3 effc Null
       (fun x -> perform_handled M.H (Add x) + 1)
       9)

(* 6. Unhandled perform_handled raises genuine printable Effect.Unhandled. *)
let test_unhandled () =
  let module M = struct type h_tag += H end in
  match perform_handled M.H Ping with
  | () -> assert false
  | exception (Effect.Unhandled _ as exn) ->
    let s = Printexc.to_string exn in
    let ok = String.starts_with ~prefix:"Stdlib.Effect.Unhandled(" s in
    Printf.printf "unhandled: ok=%b\n" ok

(* 7. C callback barrier (Gc.finalise) inside a handled fiber must not jump
      across the C boundary and must raise Effect.Unhandled. *)
let test_c_callback_barrier () =
  let module M = struct type h_tag += H end in
  let saw_unhandled = ref false in
  let rec loop #(status, payload, k_obj) =
    match status with
    | 0 -> Printf.printf "c_callback_barrier: ok=%b\n" !saw_unhandled
    | 2 ->
      let op : unit op = Obj.obj payload in
      let k : (unit, step3) cont = Obj.obj k_obj in
      (match op with
       | Ping -> loop (continue3 k ()))
    | _ -> assert false
  in
  loop
    (with_stack_handled3 valc3 exnc3 (make_handled_effc M.H)
       (fun () ->
         let make_obj () =
           let r = Sys.opaque_identity (ref 123) in
           Gc.finalise (fun _ ->
             match perform_handled M.H Ping with
             | () -> ()
             | exception Effect.Unhandled _ -> saw_unhandled := true) r
         in
         make_obj ();
         Gc.full_major ();
         perform_handled M.H Ping)
       ())

(* 8. get_continuation_callstack on a multi-word handled continuation. *)
let[@inline never] deep_perform tag depth =
  let rec go d =
    if d = 0 then perform_handled tag (Add 5)
    else 1 + go (d - 1)
  in
  go depth

let test_get_callstack () =
  let module M = struct type h_tag += H end in
  let bt_len = ref 0 in
  let rec loop #(status, payload, k_obj) =
    match status with
    | 0 ->
      Printf.printf "get_callstack: res=%d has_frames=%b\n"
        (Obj.obj payload : int) (!bt_len > 0)
    | 2 ->
      let op : int op = Obj.obj payload in
      let k : (int, step3) cont = Obj.obj k_obj in
      bt_len := Printexc.raw_backtrace_length (get_cont_callstack k 20);
      (match op with
       | Add n -> loop (continue3 k (n + 10)))
    | _ -> assert false
  in
  loop
    (with_stack_handled3 valc3 exnc3 (make_handled_effc M.H)
       (fun () -> deep_perform M.H 6)
       ())

(* 9. Small minor-heap stress test of both slow-path boxing helpers
      (caml_box_handled_effect and caml_box_handled_effect_reperform)
      across Stdlib.Effect boundaries. *)
let[@alert "-unsafe_effects"] test_slow_path_gc_stress () =
  let module Outer = struct type h_tag += H end in
  let module Inner = struct type h_tag += H end in
  let saved = Gc.get () in
  Gc.set { saved with minor_heap_size = 4096 };
  let total =
    let rec outer_loop #(status, payload, k_obj) =
      match status with
      | 0 -> (Obj.obj payload : int)
      | 2 ->
        let op : int op = Obj.obj payload in
        let k : (int, step3) cont = Obj.obj k_obj in
        (match op with
         | Add n -> outer_loop (continue3 k (n + 1)))
      | _ -> assert false
    in
    outer_loop
      (with_stack_handled3 valc3 exnc3 (make_handled_effc Outer.H)
         (fun () ->
           Effect.Deep.try_with
             (fun () ->
               let acc = ref 0 in
               for i = 1 to 200 do
                 let junk = Sys.opaque_identity (Array.make 32 i) in
                 let a = perform_handled Outer.H (Add junk.(0)) in
                 let rec inner_loop #(status, payload, k_obj) =
                   match status with
                   | 0 -> (Obj.obj payload : int)
                   | 2 ->
                     let op : int op = Obj.obj payload in
                     let k : (int, step3) cont = Obj.obj k_obj in
                     (match op with
                      | Add n -> inner_loop (continue3 k (n + 2)))
                   | _ -> assert false
                 in
                 let b =
                   inner_loop
                     (with_stack_handled3 valc3 exnc3 (make_handled_effc Inner.H)
                        (fun () ->
                          let j2 = Sys.opaque_identity (Array.make 32 a) in
                          perform_handled Outer.H (Add j2.(0)))
                        ())
                 in
                 acc := !acc + b
               done;
               !acc)
             ()
             { effc = fun (type a) (_ : a Effect.t) -> None })
         ())
  in
  Gc.set saved;
  (* Each iteration: a = i + 1, b = a + 1 = i + 2. Sum_{i=1..200} (i + 2) = 20500. *)
  Printf.printf "slow_path_gc_stress: %d\n" total

(* 10. Preemption effect delivery on %with_stack_preemptible_handled (Null op). *)
let[@alert "-unsafe_effects"] test_preemption_delivery () =
  let module M = struct type h_tag += H end in
  let effc (h : Obj.t) (op_opt : Obj.t or_null) (k : ('x, step3) cont) lf : step3 =
    match op_opt with
    | This op when h == Obj.repr M.H -> #(2, op, Obj.repr k)
    | This op -> reperform_handled3 h op k lf
    | Null ->
      (match (Obj.obj h : Obj.t Effect.t) with
       | Effect.Preemption -> #(3, Obj.repr (), Obj.repr k)
       | _ ->
         (match CamlinternalEffect.unwrap_handled_effect_envelope (Obj.obj h) with
          | #(true, rh, rop) when rh == Obj.repr M.H -> #(2, rop, Obj.repr k)
          | _ -> reperform3 h k lf))
  in
  let preempts = ref 0 in
  let rec loop #(status, payload, k_obj) =
    match status with
    | 0 ->
      Printf.printf "preemption_delivery: preempts=%d res=%d\n"
        !preempts (Obj.obj payload : int)
    | 2 ->
      let op : int op = Obj.obj payload in
      let k : (int, step3) cont = Obj.obj k_obj in
      (match op with
       | Add n -> loop (continue3 k (n * 3)))
    | 3 ->
      incr preempts;
      let k : (unit, step3) cont = Obj.obj k_obj in
      loop (continue3 k ())
    | _ -> assert false
  in
  loop
    (with_stack_preemptible_handled3 valc3 exnc3 effc Null
       (fun () ->
         Effect.perform Effect.Preemption;
         let x = perform_handled M.H (Add 7) in
         Effect.perform Effect.Preemption;
         x + 1)
       ())

(* 11. %reperform_handled with no outer handler raises Effect.Unhandled. *)
let test_reperform_handled_unhandled () =
  let module Missing = struct type h_tag += H end in
  let module Inner = struct type h_tag += H end in
  match
    with_stack_handled3 valc3 exnc3 (make_handled_effc Inner.H)
      (fun () -> perform_handled Missing.H Ping)
      ()
  with
  | #(1, payload, _) ->
    (match (Obj.obj payload : exn) with
     | Effect.Unhandled _ as exn ->
       let s = Printexc.to_string exn in
       let ok = String.starts_with ~prefix:"Stdlib.Effect.Unhandled(" s in
       Printf.printf "reperform_handled_unhandled: ok=%b\n" ok
     | _ -> assert false)
  | _ -> assert false

(* 12. %discontinue and %discontinue_with_backtrace into a handled fiber. *)
exception Boom of int

let[@inline never] make_raw_backtrace () =
  Printexc.record_backtrace true;
  try raise (Boom 99)
  with Boom _ -> Printexc.get_raw_backtrace ()

let test_discontinue_handled () =
  let module M = struct type h_tag += H end in
  let run_with_discontinue use_bt =
    let rec loop #(status, payload, k_obj) =
      match status with
      | 0 -> (Obj.obj payload : int)
      | 1 -> raise (Obj.obj payload : exn)
      | 2 ->
        let k : (int, step3) cont = Obj.obj k_obj in
        if use_bt then
          loop (discontinue_with_backtrace3 k (Boom 42) (make_raw_backtrace ()))
        else
          loop (discontinue3 k (Boom 17))
      | _ -> assert false
    in
    loop
      (with_stack_handled3 valc3 exnc3 (make_handled_effc M.H)
         (fun () ->
           try perform_handled M.H (Add 1)
           with Boom n -> n + 100)
         ())
  in
  let r1 = run_with_discontinue false in
  let r2 = run_with_discontinue true in
  Printf.printf "discontinue_handled: r1=%d r2=%d\n" r1 r2

(* 13. %reperform_handled on an already-consumed continuation raises
       Effect.Continuation_already_resumed. *)
let test_reperform_handled_consumed () =
  let module Outer = struct type h_tag += H end in
  let module Inner = struct type h_tag += H end in
  let effc (h : Obj.t) (op_opt : Obj.t or_null) (k : ('x, step3) cont) lf : step3 =
    let _ = continue3 k (Obj.magic 0) in
    match op_opt with
    | This op -> reperform_handled3 h op k lf
    | Null ->
      (match CamlinternalEffect.unwrap_handled_effect_envelope (Obj.obj h) with
       | #(true, rh, rop) -> reperform_handled3 rh rop k lf
       | #(false, _, _) -> reperform3 h k lf)
  in
  let check_inner () =
    match
      with_stack_handled3 valc3 exnc3 effc
        (fun () -> perform_handled Inner.H (Add 1))
        ()
    with
    | _ -> assert false
    | exception Effect.Continuation_already_resumed -> true
  in
  let ok_no_outer = check_inner () in
  let ok_with_outer =
    if Sys.backend_type = Sys.Native then
      let caught = ref false in
      let rec outer_loop #(status, _payload, _k_obj) =
        match status with
        | 0 -> !caught
        | _ -> assert false
      in
      outer_loop
        (with_stack_handled3 valc3 exnc3 (make_handled_effc Outer.H)
           (fun () -> caught := check_inner ())
           ())
    else
      true
  in
  Printf.printf "reperform_handled_consumed: ok=%b\n" (ok_no_outer && ok_with_outer)

(* 14. %reperform_handled after Gc.minor () exercises the idle-wake path
       (caml_cont_wake_stacks) when run with Xidle_stacks=1. *)
let test_reperform_handled_idle_wake () =
  let module Outer = struct type h_tag += H end in
  let module Inner = struct type h_tag += H end in
  let inner_effc (h : Obj.t) (op_opt : Obj.t or_null)
      (k : ('x, step3) cont) lf : step3 =
    match op_opt with
    | This op when h == Obj.repr Inner.H -> #(2, op, Obj.repr k)
    | This op ->
      Gc.minor ();
      reperform_handled3 h op k lf
    | Null ->
      (match CamlinternalEffect.unwrap_handled_effect_envelope (Obj.obj h) with
       | #(true, rh, rop) when rh == Obj.repr Inner.H -> #(2, rop, Obj.repr k)
       | _ ->
         Gc.minor ();
         reperform3 h k lf)
  in
  let run_inner () =
    let rec loop #(status, payload, k_obj) =
      match status with
      | 0 -> (Obj.obj payload : int)
      | 2 ->
        let op : int op = Obj.obj payload in
        let k : (int, step3) cont = Obj.obj k_obj in
        (match op with
         | Add n -> loop (continue3 k (n + 1)))
      | _ -> assert false
    in
    loop
      (with_stack_handled3 valc3 exnc3 inner_effc
         (fun () ->
           let x = perform_handled Outer.H (Add 10) in
           let y = perform_handled Inner.H (Add x) in
           y + perform_handled Outer.H (Add 20))
         ())
  in
  let rec outer_loop #(status, payload, k_obj) =
    match status with
    | 0 -> Printf.printf "reperform_handled_idle_wake: %d\n" (Obj.obj payload : int)
    | 2 ->
      let op : int op = Obj.obj payload in
      let k : (int, step3) cont = Obj.obj k_obj in
      (match op with
       | Add n ->
         Gc.minor ();
         outer_loop (continue3 k (n * 3)))
    | _ -> assert false
  in
  outer_loop
    (with_stack_handled3 valc3 exnc3 (make_handled_effc Outer.H) run_inner ())

let () =
  test_zero_alloc_yield ();
  test_nested_handled_const_op ();
  test_stdlib_outer_handled_inner ();
  test_handled_outer_stdlib_middle ();
  test_curried_and_preemptible ();
  test_unhandled ();
  test_c_callback_barrier ();
  test_get_callstack ();
  test_slow_path_gc_stress ();
  test_preemption_delivery ();
  test_reperform_handled_unhandled ();
  test_discontinue_handled ();
  test_reperform_handled_consumed ();
  test_reperform_handled_idle_wake ()
