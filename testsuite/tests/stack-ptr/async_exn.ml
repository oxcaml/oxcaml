(* TEST
 modules = "async_exn_stubs.c";
 flags = "-extension-universe alpha";
 include stdlib_alpha;
 {
   bytecode;
 }{
   native;
 }{
   flags += " -runtime-variant=d";
   native;
 }
*)

(* Asynchronous exceptions end uses and exposures, whether they are caught by
   [Sys.with_async_exns] or by C code. *)

module Stack_ptr = Stdlib_alpha.Stack_ptr

type cell = { mutable contents : int list }

let[@inline never] fresh i = [ Sys.opaque_identity i ]
let[@inline never] make_cell i = exclave_ stack_ { contents = fresh i }
let sum l = List.fold_left ( + ) 0 l

(* Call the function, and ignore any exception *)
external callback_ignoring_exn : (unit -> unit) -> unit
  = "callback_ignoring_exn"

let fiber f =
  Effect.Deep.match_with f ()
    { retc = Fun.id; exnc = raise; effc = (fun _ -> None) }

let[@inline never] raise_async () =
  let[@inline never] with_finaliser () =
    Gc.finalise_last (fun () -> raise Sys.Break) (Bytes.create 42)
  in
  with_finaliser ();
  Gc.full_major ();
  while true do
    ignore (Sys.opaque_identity (ref 0))
  done

let body () =
  let outer = make_cell 1 in
  Stack_ptr.expose outer ~f:(fun outer ->
    fiber (fun () ->
      let inner = make_cell 2 in
      Stack_ptr.expose inner ~f:(fun inner ->
        Stack_ptr.use outer ~f:(fun outer -> outer.contents <- fresh 3);
        Stack_ptr.use inner ~f:(fun inner ->
          inner.contents <- fresh 4;
          raise_async ()))
      [@nontail]))
  [@nontail]

(* Overwrite the part of the locals stack which [body] used. *)
let[@inline never] rec locals n (cells : cell list @ local) =
  if n = 0 then Gc.full_major ()
  else begin
    let cell = make_cell n in
    locals (n - 1) (stack_ (cell :: cells));
    assert (sum cell.contents = n)
  end

let test name catch =
  for _ = 1 to 3 do
    let cell = make_cell 5 in
    Stack_ptr.expose cell ~f:(fun ptr ->
      catch body;
      locals 50 [];
      Stack_ptr.use ptr ~f:(fun cell -> cell.contents <- fresh 6);
      locals 50 []);
    assert (sum cell.contents = 6)
  done;
  Printf.printf "%s: ok\n%!" name

let () =
  Sys.catch_break true;
  test "with_async_exns" (fun body ->
    match Sys.with_async_exns body with
    | () -> assert false
    | exception Sys.Break -> ());
  test "C" callback_ignoring_exn
