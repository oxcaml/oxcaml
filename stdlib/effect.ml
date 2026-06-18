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

external register_named_value : string -> 'a -> unit
  = "caml_register_named_value"

type 'a t = 'a eff = ..

external perform : 'a t -> 'a = "%perform"

module Handler = struct
  type t : void mod external_ many stateless immutable
  external unsafe_make : unit -> t @ local yielding = "%unbox_unit"
end

module Safe = struct
  let[@inline never] perform (_ : Handler.t @ local yielding) eff = perform eff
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

type _ t += Preemption : unit t
let () = register_named_value "Effect.Preemption" Preemption

(* A paused fiber, awaiting an 'a, which terminates with an 'x,
   equipped with a handler that produces a 'b *)
type (-'a, 'x, +'b) cont : value mod non_float

(* A last_fiber is a tagged pointer, so does not keep the fiber alive.
   It must never be the sole reference to the fiber, and is only used to cache
   the final fiber in the linked list formed by [cont.fiber->parent]. *)
type last_fiber [@@immediate]

external cont_set_last_fiber :
  _ cont -> last_fiber -> unit = "%setfield1"

external resume : ('a, _, 'b) cont -> ('c -> 'a) -> 'c -> 'b = "%resume"

type ('a,'x,'b) effc = 'a t -> ('a, 'x, 'b) cont -> last_fiber -> 'b

external with_stack :
  ('x -> 'b) ->
  (exn -> 'b) ->
  ('a . ('a,'x,'b) effc) ->
  ('d -> 'x) ->
  'd ->
  'b = "%with_stack"

type tick_outcome =
  | Preempt
  | Continue

external with_stack_preemptible :
  ('x -> 'b) ->
  (exn -> 'b) ->
  ('a . ('a,'x,'b) effc) ->
  (unit -> tick_outcome) ->
  ('d -> 'x) ->
  'd ->
  'b = "%with_stack_preemptible"

external update_cont_handler_noexc :
  ('a, 'x, _) cont ->
  ('x -> 'b) ->
  (exn -> 'b) ->
  ('a2 . ('a2, 'x, 'b) effc) ->
  (unit -> tick_outcome) or_null ->
  ('a, 'x, 'b) cont = "caml_continuation_update_handler_noexc"

(* Retrieve the stack from a [cont]inuation, update its handlers, and run
   [f x] using it. *)
let with_handler cont valuec exnc (effc : 'a. ('a, _, _) effc) tickc f x =
  resume
    (* FIXME: There's a race condition here - if multiple threads call
       [with_handler] on the same continuation at once, they could be
       interleaved, causing a segfault rather
       than an exception. *)
    (update_cont_handler_noexc cont valuec exnc effc tickc) f x

module Deep = struct

  type nonrec ('a,'b) continuation = ('a,'b) continuation

  type ('a,'b) continuation_ =
    | Cont : ('a,'x,'b) cont -> ('a, 'b) continuation_ [@@unboxed]

  let[@inline] continue (Cont k) v = resume k (fun x-> x) v

  let[@inline] discontinue (Cont k) e = resume k (fun e -> raise e) e

  let[@inline] discontinue_with_backtrace (Cont k) e bt =
    resume k (fun e -> Printexc.raise_with_backtrace e bt) e

  type ('a,'b) handler =
    { retc: 'a -> 'b;
      exnc: exn -> 'b;
      effc: 'c.'c t -> (('c,'b) continuation -> 'b) option }

  external reperform :
    'a t -> ('a, _, 'b) cont -> last_fiber -> 'b = "%reperform"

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
    let effc eff k last_fiber =
      match handler.effc eff with
      | Some f -> to_continuation f (Cont k)
      | None -> reperform eff k last_fiber
    in
    with_stack handler.retc handler.exnc effc comp arg

  type 'a effect_handler =
    { effc: 'b. 'b t -> (('b,'a) continuation -> 'a) option }

  let try_with comp arg handler =
    let effc' eff k last_fiber =
      match handler.effc eff with
      | Some f -> to_continuation f (Cont k)
      | None -> reperform eff k last_fiber
    in
    with_stack (fun x -> x) (fun e -> raise e) effc' comp arg

  let[@inline] continue k = of_continuation continue k
  let[@inline] discontinue k = of_continuation discontinue k
  let[@inline] discontinue_with_backtrace k =
    of_continuation discontinue_with_backtrace k

  module Safe = struct
    type ('a,'b) handler =
      { retc: Handler.t @ local -> 'a -> 'b;
        exnc: Handler.t @ local -> exn -> 'b;
        effc: 'c. Handler.t @ local -> 'c t
              -> (('c,'b) continuation -> 'b) option @ local }

    type 'a effect_handler =
      { effc: 'b. Handler.t @ local -> 'b t
              -> (('b,'a) continuation -> 'a) option @ local }

    let match_with comp arg (handler : (_, _) handler) =
      let effc eff k last_fiber =
        match handler.effc (Handler.unsafe_make ()) eff with
        | Some f -> to_continuation f (Cont k) [@nontail]
        | None -> reperform eff k last_fiber
      in
      with_stack
        (fun x -> handler.retc (Handler.unsafe_make ()) x [@nontail])
        (fun e -> handler.exnc (Handler.unsafe_make ()) e [@nontail])
        effc
        (fun arg -> comp (Handler.unsafe_make ()) arg [@nontail])
        arg

    let try_with comp arg (handler : _ effect_handler) =
      let effc' eff k last_fiber =
        match handler.effc (Handler.unsafe_make ()) eff with
        | Some f -> to_continuation f (Cont k) [@nontail]
        | None -> reperform eff k last_fiber
      in
      with_stack (fun x -> x) (fun e -> raise e) effc'
        (fun arg -> comp (Handler.unsafe_make ()) arg [@nontail])
        arg
  end

  module Preemptible = struct
    type ('a,'b) handler =
      { retc: 'a -> 'b;
        exnc: exn -> 'b;
        effc: 'c.'c t -> (('c,'b) continuation -> 'b) option;
        tickc: unit -> tick_outcome }

    let match_with comp arg handler =
      let effc eff k last_fiber =
        match handler.effc eff with
        | Some f ->
          cont_set_last_fiber k last_fiber;
          to_continuation f (Cont k)
        | None -> reperform eff k last_fiber
      in
      with_stack_preemptible
        handler.retc handler.exnc effc handler.tickc
        comp arg

    let try_with ~on_tick comp arg (handler : _ effect_handler) =
      match_with comp arg
        { retc = Fun.id
        ; exnc = raise
        ; effc = handler.effc
        ; tickc = on_tick
        };
    ;;

    module Safe = struct
      type ('a,'b) handler =
        { retc: Handler.t @ local -> 'a -> 'b;
          exnc: Handler.t @ local -> exn -> 'b;
          effc: 'c. Handler.t @ local -> 'c t
                -> (('c,'b) continuation -> 'b) option @ local;
          tickc: unit -> tick_outcome }

      let match_with comp arg (handler : (_, _) handler) =
        let effc eff k last_fiber =
          match handler.effc (Handler.unsafe_make ()) eff with
          | Some f ->
            cont_set_last_fiber k last_fiber;
            to_continuation f (Cont k) [@nontail]
          | None -> reperform eff k last_fiber
        in
        with_stack_preemptible
          (fun x -> handler.retc (Handler.unsafe_make ()) x [@nontail])
          (fun e -> handler.exnc (Handler.unsafe_make ()) e [@nontail])
          effc handler.tickc
          (fun arg -> comp (Handler.unsafe_make ()) arg [@nontail])
          arg

      let try_with ~on_tick comp arg
            (handler : _ Safe.effect_handler) =
        match_with comp arg
          { retc = (fun _ x -> x);
            exnc = (fun _ e -> raise e);
            effc = (fun (type c) h (eff : c t) ->
              exclave_ handler.effc h eff);
            tickc = on_tick }
    end
  end

  external get_callstack :
    ('a,'b) continuation -> int -> Printexc.raw_backtrace =
    "caml_get_continuation_callstack"
end

module Shallow = struct

  type ('a,'b) continuation =
    | Cont : ('a,'b,'x) cont -> ('a,'b) continuation [@@unboxed]

  let fiber : type a b. (a -> b) -> (a, b) continuation = fun f ->
    let module M = struct type _ t += Initial_setup__ : a t end in
    let exception E of (a,b) continuation in
    let f' () = f (perform M.Initial_setup__) in
    let error _ = failwith "impossible" in
    let effc (type a2) (eff : a2 t) (k : (a2,b,_) cont) _last_fiber =
      match eff with
      | M.Initial_setup__ -> raise_notrace (E (Cont k))
      (* We need to handle [Preemption] here since it's triggered automatically
         on a timer, and might arrive while we're setting up the fiber *)
      | Preemption ->
          resume k (fun x -> x) ()
      | _ -> error ()
    in
    match with_stack error error effc f' () with
    | exception E k -> k
    | _ -> error ()

  type ('a,'b) handler =
    { retc: 'a -> 'b;
      exnc: exn -> 'b;
      effc: 'c.'c t -> (('c,'a) continuation -> 'b) option }

  external reperform :
    'a t -> ('a, 'b, _) cont -> last_fiber -> 'c = "%reperform"

  let continue_gen (Cont k) resume_fun v handler =
    let effc eff k last_fiber =
      match handler.effc eff with
      | Some f -> f (Cont k)
      | None -> reperform eff k last_fiber
    in
    with_handler k handler.retc handler.exnc effc Null resume_fun v

  let continue_with k v handler =
    continue_gen k (fun x -> x) v handler

  let discontinue_with k v handler =
    continue_gen k (fun e -> raise e) v handler

  let discontinue_with_backtrace k v bt handler =
    continue_gen k (fun e -> Printexc.raise_with_backtrace e bt) v handler

  module Safe = struct
    let fiber f =
      fiber (fun arg -> f (Handler.unsafe_make ()) arg [@nontail])
  end

  module Preemptible = struct
    type ('a,'b) handler =
        { retc: 'a -> 'b;
          exnc: exn -> 'b;
          effc: 'c.'c t -> (('c,'a) continuation -> 'b) option;
          tickc: unit -> tick_outcome }

    let continue_gen (Cont k) resume_fun v handler =
      let effc eff k last_fiber =
        match handler.effc eff with
        | Some f ->
          cont_set_last_fiber k last_fiber;
          f (Cont k)
        | None -> reperform eff k last_fiber
      in
      with_handler k handler.retc handler.exnc effc (This handler.tickc)
        resume_fun v

    let continue_with k v handler =
      continue_gen k (fun x -> x) v handler

    let discontinue_with k v handler =
      continue_gen k (fun e -> raise e) v handler

    let discontinue_with_backtrace k v bt handler =
      continue_gen k (fun e -> Printexc.raise_with_backtrace e bt) v handler

    module Safe = struct
      type ('a,'b) handler =
          { retc: Handler.t @ local -> 'a -> 'b;
            exnc: Handler.t @ local -> exn -> 'b;
            effc: 'c. Handler.t @ local -> 'c t
                  -> (('c,'a) continuation -> 'b) option @ local;
            tickc: unit -> tick_outcome }

      let continue_gen (Cont k) resume_fun v (handler : (_, _) handler) =
        let effc eff k last_fiber =
          match handler.effc (Handler.unsafe_make ()) eff with
          | Some f ->
            cont_set_last_fiber k last_fiber;
            f (Cont k) [@nontail]
          | None -> reperform eff k last_fiber
        in
        with_handler k
          (fun x -> handler.retc (Handler.unsafe_make ()) x [@nontail])
          (fun e -> handler.exnc (Handler.unsafe_make ()) e [@nontail])
          effc (This handler.tickc)
          resume_fun v

      let continue_with k v handler =
        continue_gen k (fun x -> x) v handler

      let discontinue_with k v handler =
        continue_gen k (fun e -> raise e) v handler

      let discontinue_with_backtrace k v bt handler =
        continue_gen k (fun e -> Printexc.raise_with_backtrace e bt) v handler
    end
  end

  external get_callstack :
    ('a,'b) continuation -> int -> Printexc.raw_backtrace =
    "caml_get_continuation_callstack"
end
