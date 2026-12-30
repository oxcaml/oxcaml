(* TEST
   include unix;
   hasunix;
   poll_insertion;
   { native; }
*)

(* Test real timer-driven preemption interleaved with %perform_handled
   on a %with_stack_preemptible_handled multi-word stack. *)

type ('a, 'b : any) cont
type last_fiber
type h_tag = ..
type _ op = Step : int -> int op
type step3 = #(int * Obj.t * Obj.t)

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
  :  Obj.t -> Obj.t -> ('a, step3) cont -> last_fiber -> step3
  = "%reperform_handled"
external reperform3 : Obj.t -> ('a, step3) cont -> last_fiber -> step3 = "%reperform"
external continue3 : ('a, step3) cont -> 'a -> step3 = "%continue"

let valc3 (x : 'a) : step3 = #(0, Obj.repr x, Obj.repr ())
let exnc3 (e : exn) : step3 = #(1, Obj.repr e, Obj.repr ())

let () =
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
  let ops = ref 0 in
  let res =
    Domain.Tick.with_ ~interval_usec:20_000 (fun () ->
      let rec loop #(status, payload, k_obj) =
        match status with
        | 0 -> (Obj.obj payload : int)
        | 2 ->
          incr ops;
          let op : int op = Obj.obj payload in
          let k : (int, step3) cont = Obj.obj k_obj in
          (match op with
           | Step n -> loop (continue3 k (n + 1)))
        | 3 ->
          incr preempts;
          let k : (unit, step3) cont = Obj.obj k_obj in
          loop (continue3 k ())
        | _ -> assert false
      in
      let r =
        loop
          (with_stack_preemptible_handled3 valc3 exnc3 effc
             (This (fun () -> Effect.Preempt))
             (fun () ->
               let start_at = Sys.time () in
               let acc = ref 0 in
               while !preempts < 3 do
                 if Sys.time () -. start_at > 10. then failwith "Timed out";
                 acc := perform_handled M.H (Step !acc)
               done;
               !acc)
             ())
      in
      { Modes.Global.global =
          { Modes.Aliased.aliased = { Modes.Many.many = r } } })
  in
  let final_acc = res.global.aliased.many in
  assert (!preempts >= 3);
  assert (final_acc = !ops && !ops > 0);
  Printf.printf "handled_preempt: ok\n"
