(**************************************************************************)
(*                                                                        *)
(*                                 OCaml                                  *)
(*                                                                        *)
(*      KC Sivaramakrishnan, Indian Institute of Technology, Madras       *)
(*                                                                        *)
(*   Copyright 2021 Indian Institute of Technology, Madras                *)
(*                                                                        *)
(*   All rights reserved.  This file is distributed under the terms of    *)
(*   the GNU Lesser General Public License version 2.1, with the          *)
(*   special exception on linking described in the file LICENSE.          *)
(*                                                                        *)
(**************************************************************************)

open! Stdlib

type 'a t = 'a eff = ..

let[@inline] or_null_of_opt = function
  | Some x -> This x
  | None -> Null

external perform : 'a t -> 'a = "%perform"

module Handler = struct
  type t : void mod external_ many stateless immutable
  external unsafe_make : unit -> t @ yielding = "%unbox_unit"
end

module Safe = struct
  let[@inline never] perform (_ : Handler.t @ yielding) eff = perform eff
end

exception Out_of_fibers = Out_of_fibers

type exn += Unhandled: 'a t -> exn

exception Continuation_already_resumed

let () =
  let printer = function
    | Unhandled x ->
        let msg = Printf.sprintf "Stdlib.Effect.Unhandled(%s)"
            (Printexc.string_of_extension_constructor @@ Obj.repr x)
        in
        Some msg
    | _ -> None
  in
  (* need magic because jkind doesn't know [t] crosses portability and
    contention  *)
  Printexc.Safe.register_printer (Obj.magic_portable printer)

(* Register the exceptions so that the runtime can access it *)
type _ t += Should_not_see_this__ : unit t
let _ = Callback.Safe.register_exception "Effect.Unhandled"
          (Unhandled Should_not_see_this__)
let _ = Callback.Safe.register_exception "Effect.Continuation_already_resumed"
          Continuation_already_resumed

(* A paused fiber, awaiting an 'a, which terminates with an 'x,
   equipped with a handler that produces a 'b *)
type (-'a, 'x, +'b) cont : value mod non_float

(* A last_fiber is a tagged pointer, so does not keep the fiber alive.
   It must never be the sole reference to the fiber, and is only used to cache
   the final fiber in the linked list formed by [cont.fiber->parent]. *)
type last_fiber [@@immediate]

type ('a,'x,'b) effc = 'a t -> ('a, 'x, 'b) cont @ unique -> last_fiber -> 'b

type tick_outcome =
  | Preempt
  | Continue

module Prim = struct
  external register_named_value : string -> 'a -> unit
    = "caml_register_named_value"

  external continue : ('a, _, 'b) cont @ unique -> 'a -> 'b = "%continue"
  external discontinue : ('a, _, 'b) cont @ unique -> exn -> 'b = "%discontinue"
  external discontinue_with_backtrace :
    ('a, _, 'b) cont @ unique -> exn -> Printexc.raw_backtrace -> 'b
    = "%discontinue_with_backtrace"

  external reperform :
    'a t -> ('a, 'x, 'b) cont @ unique -> last_fiber -> 'c = "%reperform"

  external with_stack :
    ('x -> 'b) ->
    (exn -> 'b) ->
    ('a . ('a,'x,'b) effc) ->
    ('d -> 'x) ->
    'd ->
    'b = "%with_stack"

  external with_stack_preemptible :
    ('x -> 'b) ->
    (exn -> 'b) ->
    ('a . ('a,'x,'b) effc) ->
    (unit -> tick_outcome) or_null ->
    ('d -> 'x) ->
    'd ->
    'b = "%with_stack_preemptible"

  external update_cont_handler_noexc :
    ('a, 'x, _) cont @ unique ->
    ('x -> 'b) ->
    (exn -> 'b) ->
    ('a2 . ('a2, 'x, 'b) effc) ->
    (unit -> tick_outcome) or_null ->
    ('a, 'x, 'b) cont @ unique = "caml_continuation_update_handler_noexc"

  external get_callstack :
    ('a, 'x, 'b) cont -> int -> Printexc.raw_backtrace =
    "caml_get_continuation_callstack"

  external wake_cont_noexc :
    ('a, 'x, 'b) cont @ local -> bool = "caml_continuation_wake_noexc"
    [@@noalloc]
end

(* Sentinel stored in a continuation's atomic cell once it has been resumed.
   Using a non-zero-sized [Abstract_tag] block (not a 0-size atom, which
   [Marshal] serializes by tag) ensures that structural comparison and
   marshaling (including with [Marshal.Closures]) of an already-resumed
   continuation still raise [Invalid_argument], while hashing succeeds. *)
let empty_cont : Obj.t = Obj.new_block Obj.abstract_tag 1

(* A 1-field atomic shim holding either a live raw [cont] or [empty_cont].
   Must remain a 1-field tag-0 mutable block so [lambda/translcore.ml] can
   construct it directly for [match ... with effect]. *)
type ('a, 'x, 'b) cont_shim = Obj.t Atomic.t

let[@inline] make_cont_shim (k : ('a, 'x, 'b) cont @ unique) :
    ('a, 'x, 'b) cont_shim =
  Atomic.make (Obj.repr k)

let[@inline] take_cont_shim (shim : ('a, 'x, 'b) cont_shim) :
    ('a, 'x, 'b) cont @ unique =
  let raw = Atomic.exchange shim empty_cont in
  if raw == empty_cont then raise Continuation_already_resumed
  else begin
    let k : ('a, 'x, 'b) cont = Obj.magic raw in
    if not (Prim.wake_cont_noexc k) then begin
      Atomic.set shim raw;
      raise Out_of_fibers
    end;
    Obj.magic_unique k
  end

let get_callstack_shim (shim : ('a, 'x, 'b) cont_shim) n =
  let raw = Atomic.exchange shim empty_cont in
  if raw == empty_cont then raise Continuation_already_resumed
  else
    match Prim.get_callstack (Obj.magic raw) n with
    | bt ->
      Atomic.set shim raw;
      bt
    | exception exn ->
      Atomic.set shim raw;
      raise exn

type _ t += Preemption : unit t
let () = Prim.register_named_value "Effect.Preemption" Preemption

(* We need [continue] (and the other resumption functions below) to take a
   [Handler.t @ yielding] so that it (and things that call it, such as
   Shallow.continue_with) is always inferred to be a yielding function
   application, since resuming a continuation might perform effects (since the
   computation in the continuation itself might perform effects). This is
   depended on by the JSOO compiler to ensure that this doesn't direct-call as
   opposed to being CPSed *)
let[@inline] continue (_h : Handler.t @ yielding) (cont @ unique) v =
  Prim.continue cont v

let[@inline] discontinue (_h : Handler.t @ yielding) (cont @ unique) e =
  Prim.discontinue cont e

let[@inline] discontinue_with_backtrace (_h : Handler.t @ yielding)
    (cont @ unique) e bt =
  Prim.discontinue_with_backtrace cont e bt

(* Retrieve the stack from a [cont]inuation, update its handlers, and resume it.

   FIXME: the following functions are [@inline never] to assure there are no
   poll points between updating the handlers and resuming the continuation.
   If the continuation is old and the handlers are young, entering the GC
   would cause the handlers to be forgotten. This should really be fixed by
   making the continue primitive update the handlers. *)

let[@inline never] continue_with_handler (_h : Handler.t @ yielding)
    (shim : (_, _, _) cont_shim) valuec exnc (effc : 'a. ('a, _, _) effc)
    tickc v =
  let cont = take_cont_shim shim in
  Prim.continue (Prim.update_cont_handler_noexc cont valuec exnc effc tickc) v

let[@inline never] discontinue_with_handler (_h : Handler.t @ yielding)
    (shim : (_, _, _) cont_shim) valuec exnc (effc : 'a. ('a, _, _) effc)
    tickc e =
  let cont = take_cont_shim shim in
  Prim.discontinue
    (Prim.update_cont_handler_noexc cont valuec exnc effc tickc) e

let[@inline never] discontinue_with_handler_with_backtrace
    (_h : Handler.t @ yielding) (shim : (_, _, _) cont_shim) valuec exnc
    (effc : 'a. ('a, _, _) effc) tickc e bt =
  let cont = take_cont_shim shim in
  Prim.discontinue_with_backtrace
    (Prim.update_cont_handler_noexc cont valuec exnc effc tickc) e bt

let[@inline] split_tls comp =
  let keys = Domain.Safe.TLS.Private.get_initial_keys () in
  fun arg -> Domain.Safe.TLS.Private.set_initial_keys keys; comp arg

module Deep = struct

  type nonrec ('a,'b) continuation = ('a,'b) continuation

  type ('a,'b) continuation_ =
    | Cont : ('a,'x,'b) cont_shim -> ('a, 'b) continuation_ [@@unboxed]

  let[@inline] continue (Cont shim) v =
    continue (Handler.unsafe_make ()) (take_cont_shim shim) v

  let[@inline] discontinue (Cont shim) e =
    discontinue (Handler.unsafe_make ()) (take_cont_shim shim) e

  let[@inline] discontinue_with_backtrace (Cont shim) e bt =
    discontinue_with_backtrace (Handler.unsafe_make ())
      (take_cont_shim shim) e bt

  type ('a,'b) handler =
    { retc: 'a -> 'b;
      exnc: exn -> 'b;
      effc: 'c.'c t -> (('c,'b) continuation -> 'b) option }

  (* FIXME Upstream the 3-parameter version of continuation and use it to
           maintain type safety here. *)
  let[@inline]
    to_continuation
      (f : (_ continuation -> 'a) @ local)
      (k : _ continuation_)
    =
    f (Obj.magic k)

  let[@inline] of_continuation (f : _ continuation_ -> 'a) (k : _ continuation)
      =
    f (Obj.magic k)

  let match_with comp arg handler =
    let effc eff (k @ unique) last_fiber =
      match handler.effc eff with
      | Some f -> to_continuation f (Cont (make_cont_shim k)) [@nontail]
      | None -> Prim.reperform eff k last_fiber
    in
    Prim.with_stack handler.retc handler.exnc effc comp arg

  type 'a effect_handler =
    { effc: 'b. 'b t -> (('b,'a) continuation -> 'a) option }

  let try_with comp arg handler =
    let effc' eff (k @ unique) last_fiber =
      match handler.effc eff with
      | Some f -> to_continuation f (Cont (make_cont_shim k)) [@nontail]
      | None -> Prim.reperform eff k last_fiber
    in
    Prim.with_stack (fun x -> x) (fun e -> raise e) effc' comp arg

  let[@inline] continue k = of_continuation continue k
  let[@inline] discontinue k = of_continuation discontinue k
  let[@inline] discontinue_with_backtrace k =
    of_continuation discontinue_with_backtrace k

  module Safe = struct
    let match_with comp arg handler =
      match_with (fun arg -> comp (Handler.unsafe_make ()) arg) arg
        handler

    let try_with comp arg handler =
      try_with (fun arg -> comp (Handler.unsafe_make ()) arg) arg
        handler

    module With_handler = struct
      type ('a,'b) handler =
        { retc: Handler.t @ local -> 'a -> 'b;
          exnc: Handler.t @ local -> exn -> 'b;
          effc: 'c. Handler.t @ local -> 'c t
                -> (('c,'b) continuation -> 'b) option @ local }

      type 'a effect_handler =
        { effc: 'b. Handler.t @ local -> 'b t
                -> (('b,'a) continuation -> 'a) option @ local }

      let match_with (_h : Handler.t @ yielding) comp arg
            (handler : (_, _) handler) =
        let effc eff (k @ unique) last_fiber =
          match handler.effc (Handler.unsafe_make ()) eff with
          | Some f -> to_continuation f (Cont (make_cont_shim k)) [@nontail]
          | None -> Prim.reperform eff k last_fiber
        in
        Prim.with_stack
          (fun x -> handler.retc (Handler.unsafe_make ()) x)
          (fun e -> handler.exnc (Handler.unsafe_make ()) e)
          effc
          (fun arg -> comp (Handler.unsafe_make ()) arg)
          arg

      let try_with (_h : Handler.t @ local) comp arg
            (handler : _ effect_handler) =
        let effc' eff (k @ unique) last_fiber =
          match handler.effc (Handler.unsafe_make ()) eff with
          | Some f -> to_continuation f (Cont (make_cont_shim k)) [@nontail]
          | None -> Prim.reperform eff k last_fiber
        in
        Prim.with_stack (fun x -> x) (fun e -> raise e) effc'
          (fun arg -> comp (Handler.unsafe_make ()) arg)
          arg
    end
  end

  module Preemptible = struct
    type ('a,'b) handler =
      { retc: 'a -> 'b;
        exnc: exn -> 'b;
        effc: 'c.'c t -> (('c,'b) continuation -> 'b) option;
        tickc: (unit -> tick_outcome) or_null }

    let match_with comp arg handler =
      let effc eff (k @ unique) last_fiber =
        match handler.effc eff with
        | Some f -> to_continuation f (Cont (make_cont_shim k)) [@nontail]
        | None -> Prim.reperform eff k last_fiber
      in
      Prim.with_stack_preemptible
        handler.retc handler.exnc effc handler.tickc
        (split_tls comp) arg

    let try_with ?on_tick comp arg (handler : _ effect_handler) =
      match_with comp arg
        { retc = Fun.id
        ; exnc = raise
        ; effc = handler.effc
        ; tickc = or_null_of_opt on_tick
        };
    ;;

    module Safe = struct
      let match_with comp arg handler =
        match_with (fun arg -> comp (Handler.unsafe_make ()) arg)
          arg handler

      let try_with ?on_tick comp arg handler =
        try_with ?on_tick
          (fun arg -> comp (Handler.unsafe_make ()) arg)
          arg handler

      module With_handler = struct
        type ('a,'b) handler =
          { retc: Handler.t @ local -> 'a -> 'b;
            exnc: Handler.t @ local -> exn -> 'b;
            effc: 'c. Handler.t @ local -> 'c t
                  -> (('c,'b) continuation -> 'b) option @ local;
            tickc: (unit -> tick_outcome) or_null }

        let match_with (_h : Handler.t @ local) comp arg
            (handler : (_, _) handler) =
          let effc eff (k @ unique) last_fiber =
            match handler.effc (Handler.unsafe_make ()) eff with
            | Some f -> to_continuation f (Cont (make_cont_shim k)) [@nontail]
            | None -> Prim.reperform eff k last_fiber
          in
          Prim.with_stack_preemptible
            (fun x -> handler.retc (Handler.unsafe_make ()) x)
            (fun e -> handler.exnc (Handler.unsafe_make ()) e)
            effc handler.tickc
            (split_tls (fun arg -> comp (Handler.unsafe_make ()) arg))
            arg

        let try_with (h @ local) ?on_tick comp arg
              (handler : _ Safe.With_handler.effect_handler) =
          match_with h comp arg
            { retc = (fun _ x -> x);
              exnc = (fun _ e -> raise e);
              effc = (fun (type c) hh (eff : c t) ->
                exclave_ handler.effc hh eff);
              tickc = or_null_of_opt on_tick }
      end
    end
  end

  let get_callstack k n =
    of_continuation (fun (Cont shim) -> get_callstack_shim shim n) k
end

module Shallow = struct

  type ('a,'b) continuation =
    | Cont : ('a,'b,'x) cont_shim -> ('a,'b) continuation [@@unboxed]

  let make_fiber : type a b.
      preemptible:bool -> (a -> b) -> (a, b) continuation =
    fun ~preemptible f ->
    let module M = struct type _ t += Initial_setup__ : a t end in
    let exception E of (a,b) continuation in
    let f' () = f (Safe.perform (Handler.unsafe_make ()) M.Initial_setup__) in
    let error _ = failwith "impossible" in
    let effc (type a2) (eff : a2 t) (k : (a2,b,_) cont @ unique) _last_fiber =
      match eff with
      | M.Initial_setup__ -> raise_notrace (E (Cont (make_cont_shim k)))
      (* We need to handle [Preemption] here since it's triggered automatically
         on a timer, and might arrive while we're setting up the fiber *)
      | Preemption ->
          continue (Handler.unsafe_make ()) k ()
      | _ -> error ()
    in
    match
      if preemptible
      then Prim.with_stack_preemptible error error effc Null f' ()
      else Prim.with_stack error error effc f' ()
    with
    | exception E k -> k
    | _ -> error ()

  let fiber f = make_fiber ~preemptible:false f

  type ('a,'b) handler =
    { retc: 'a -> 'b;
      exnc: exn -> 'b;
      effc: 'c.'c t -> (('c,'a) continuation -> 'b) option }

  let continue_with (Cont shim) v handler =
    let effc eff (k @ unique) last_fiber =
      match handler.effc eff with
      | Some f -> f (Cont (make_cont_shim k))
      | None -> Prim.reperform eff k last_fiber
    in
    continue_with_handler (Handler.unsafe_make ())
      shim handler.retc handler.exnc effc Null v

  let discontinue_with (Cont shim) e handler =
    let effc eff (k @ unique) last_fiber =
      match handler.effc eff with
      | Some f -> f (Cont (make_cont_shim k))
      | None -> Prim.reperform eff k last_fiber
    in
    discontinue_with_handler (Handler.unsafe_make ())
      shim handler.retc handler.exnc effc Null e

  let discontinue_with_backtrace (Cont shim) e bt handler =
    let effc eff (k @ unique) last_fiber =
      match handler.effc eff with
      | Some f -> f (Cont (make_cont_shim k))
      | None -> Prim.reperform eff k last_fiber
    in
    discontinue_with_handler_with_backtrace (Handler.unsafe_make ())
      shim handler.retc handler.exnc effc Null e bt

  module Safe = struct
    let fiber f =
      fiber (fun arg -> f (Handler.unsafe_make ()) arg)

    module With_handler = struct
      type ('a,'b) handler =
        { retc: Handler.t @ local -> 'a -> 'b;
          exnc: Handler.t @ local -> exn -> 'b;
          effc: 'c. Handler.t @ local -> 'c t
                -> (('c,'a) continuation -> 'b) option @ local }

      let continue_with (h : Handler.t @ yielding) (Cont shim) v
            (handler : (_, _) handler) =
        let effc eff (k @ unique) last_fiber =
          match handler.effc (Handler.unsafe_make ()) eff with
          | Some f -> f (Cont (make_cont_shim k)) [@nontail]
          | None -> Prim.reperform eff k last_fiber
        in
        continue_with_handler h shim
          (fun x -> handler.retc (Handler.unsafe_make ()) x)
          (fun e -> handler.exnc (Handler.unsafe_make ()) e)
          effc Null v

      let discontinue_with (h : Handler.t @ yielding) (Cont shim) e
            (handler : (_, _) handler) =
        let effc eff (k @ unique) last_fiber =
          match handler.effc (Handler.unsafe_make ()) eff with
          | Some f -> f (Cont (make_cont_shim k)) [@nontail]
          | None -> Prim.reperform eff k last_fiber
        in
        discontinue_with_handler h shim
          (fun x -> handler.retc (Handler.unsafe_make ()) x)
          (fun e -> handler.exnc (Handler.unsafe_make ()) e)
          effc Null e

      let discontinue_with_backtrace (h : Handler.t @ yielding) (Cont shim) e bt
            (handler : (_, _) handler) =
        let effc eff (k @ unique) last_fiber =
          match handler.effc (Handler.unsafe_make ()) eff with
          | Some f -> f (Cont (make_cont_shim k)) [@nontail]
          | None -> Prim.reperform eff k last_fiber
        in
        discontinue_with_handler_with_backtrace h shim
          (fun x -> handler.retc (Handler.unsafe_make ()) x)
          (fun e -> handler.exnc (Handler.unsafe_make ()) e)
          effc Null e bt
    end
  end

  module Preemptible = struct
    type nonrec ('a,'b) continuation = ('a,'b) continuation

    let fiber f = make_fiber ~preemptible:true (split_tls f)

    type ('a,'b) handler =
        { retc: 'a -> 'b;
          exnc: exn -> 'b;
          effc: 'c.'c t -> (('c,'a) continuation -> 'b) option;
          tickc: (unit -> tick_outcome) or_null }

    let continue_with (Cont shim) v handler =
      let effc eff (k @ unique) last_fiber =
        match handler.effc eff with
        | Some f -> f (Cont (make_cont_shim k))
        | None -> Prim.reperform eff k last_fiber
      in
      continue_with_handler (Handler.unsafe_make ())
        shim handler.retc handler.exnc effc handler.tickc v

    let discontinue_with (Cont shim) e handler =
      let effc eff (k @ unique) last_fiber =
        match handler.effc eff with
        | Some f -> f (Cont (make_cont_shim k))
        | None -> Prim.reperform eff k last_fiber
      in
      discontinue_with_handler (Handler.unsafe_make ())
        shim handler.retc handler.exnc effc handler.tickc e

    let discontinue_with_backtrace (Cont shim) e bt handler =
      let effc eff (k @ unique) last_fiber =
        match handler.effc eff with
        | Some f -> f (Cont (make_cont_shim k))
        | None -> Prim.reperform eff k last_fiber
      in
      discontinue_with_handler_with_backtrace (Handler.unsafe_make ())
        shim handler.retc handler.exnc effc handler.tickc e bt

    module Safe = struct
      let fiber f =
        fiber (fun arg -> f (Handler.unsafe_make ()) arg)

      module With_handler = struct
        type ('a,'b) handler =
            { retc: Handler.t @ local -> 'a -> 'b;
              exnc: Handler.t @ local -> exn -> 'b;
              effc: 'c. Handler.t @ local -> 'c t
                    -> (('c,'a) continuation -> 'b) option @ local;
              tickc: (unit -> tick_outcome) or_null }

        let continue_with (h : Handler.t @ yielding) (Cont shim) v
              (handler : (_, _) handler) =
          let effc eff (k @ unique) last_fiber =
            match handler.effc (Handler.unsafe_make ()) eff with
            | Some f -> f (Cont (make_cont_shim k)) [@nontail]
            | None -> Prim.reperform eff k last_fiber
          in
          continue_with_handler h shim
            (fun x -> handler.retc (Handler.unsafe_make ()) x)
            (fun e -> handler.exnc (Handler.unsafe_make ()) e)
            effc handler.tickc v

        let discontinue_with (h : Handler.t @ yielding) (Cont shim) e
              (handler : (_, _) handler) =
          let effc eff (k @ unique) last_fiber =
            match handler.effc (Handler.unsafe_make ()) eff with
            | Some f -> f (Cont (make_cont_shim k)) [@nontail]
            | None -> Prim.reperform eff k last_fiber
          in
          discontinue_with_handler h shim
            (fun x -> handler.retc (Handler.unsafe_make ()) x)
            (fun e -> handler.exnc (Handler.unsafe_make ()) e)
            effc handler.tickc e

        let discontinue_with_backtrace (h : Handler.t @ yielding) (Cont shim)
              e bt (handler : (_, _) handler) =
          let effc eff (k @ unique) last_fiber =
            match handler.effc (Handler.unsafe_make ()) eff with
            | Some f -> f (Cont (make_cont_shim k)) [@nontail]
            | None -> Prim.reperform eff k last_fiber
          in
          discontinue_with_handler_with_backtrace h shim
            (fun x -> handler.retc (Handler.unsafe_make ()) x)
            (fun e -> handler.exnc (Handler.unsafe_make ()) e)
            effc handler.tickc e bt
      end
    end

    let get_callstack (Cont shim) n = get_callstack_shim shim n
  end

  let get_callstack (Cont shim) n = get_callstack_shim shim n
end
