(* TEST
   { bytecode; }
   { native; }
*)

open Effect

type _ t +=
  | Get : int t
  | Put : int -> unit t
  | Ask : unit t

exception Boom

let test_discontinue () =
  let r =
    Deep.try_with
      (fun () ->
        try
          perform Ask;
          assert false
        with Boom -> 99)
      ()
      { effc = fun (type a) (e : a t) ->
          match e with
          | Ask -> This (fun (k : (a, _) Deep.continuation @ unique) ->
              Deep.discontinue k Boom)
          | _ -> Null }
  in
  assert (r = 99);
  print_endline "discontinue ok"

let test_unhandled () =
  match perform Ask with
  | () -> assert false
  | exception Unhandled Ask -> print_endline "unhandled ok"

let test_callstack_cmphash_marshal () =
  Deep.try_with (fun () -> perform Ask) ()
    { effc = fun (type a) (e : a t) ->
        match e with
        | Ask -> This (fun (k : (a, _) Deep.continuation @ unique) ->
            let bt = Deep.get_callstack (borrow_ k) 10 in
            assert (Printexc.raw_backtrace_length bt > 0);
            Deep.continue k ())
        | _ -> Null };
  Deep.try_with (fun () -> perform Ask) ()
    { effc = fun (type a) (e : a t) ->
        match e with
        | Ask -> This (fun (k : (a, _) Deep.continuation @ unique) ->
            (match k = k with
             | _ -> assert false
             | exception Invalid_argument _ -> ());
            let _ = Hashtbl.hash k in
            (match Marshal.to_string k [] with
             | _ -> assert false
             | exception Invalid_argument _ -> ());
            print_endline "callstack_cmphash_marshal ok")
        | _ -> Null }

let test_shallow_state () =
  let rec loop : type a. int -> (a, int) Shallow.continuation @ unique -> a -> int =
    fun st k v ->
      Shallow.continue_with k v
        { retc = (fun r -> r + st);
          exnc = raise;
          effc = fun (type b) (e : b t) ->
            match e with
            | Get -> This (fun (k : (b, _) Shallow.continuation @ unique) ->
                loop st k st)
            | Put s -> This (fun (k : (b, _) Shallow.continuation @ unique) ->
                loop s k ())
            | _ -> Null }
  in
  let k =
    Shallow.fiber (fun () ->
      let a = perform Get in
      perform (Put (a + 10));
      let b = perform Get in
      perform (Put (b * 2));
      perform Get)
  in
  let res = loop 5 k () in
  (* a=5, st=15, b=15, st=30, ret=30 -> 30 + 30 = 60 *)
  assert (res = 60);
  print_endline "shallow_state ok"

let () =
  test_discontinue ();
  test_unhandled ();
  test_callstack_cmphash_marshal ();
  test_shallow_state ()
