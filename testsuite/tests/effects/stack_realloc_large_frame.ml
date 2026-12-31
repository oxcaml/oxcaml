(* TEST
 flags += " -O3";
 stack-checks;
 native;
*)

(* A function that only makes calls on some paths can allocate a frame that is
   almost as big as the space that callers must leave, before it checks for
   space on one of these paths. The call that grows the stack then has very
   little space left. On arm64 it used to overwrite the end of the [stack_info]
   just below the stack, which made the fiber look like the root of a task, so
   that dynamic bindings of its parents were ignored.

   The functions below have such frames, of a range of sizes that includes the
   biggest one on arm64. They run in new fibers under a number of frames that
   goes from 0 to 40, so that some have as little space as possible. *)

external freeze_scope : unit -> Obj.t or_null = "caml_dynamic_freeze_scope"

let[@inline never] nop () = ()

type four = #(int * int * int * int)

let[@inline always] load4 a i : four =
  #( Array.unsafe_get a i,
     Array.unsafe_get a (i + 1),
     Array.unsafe_get a (i + 2),
     Array.unsafe_get a (i + 3) )

let[@inline always] add4 s (#(w, x, y, z) : four) =
  (((((((s * 3) + w) * 3) + x) * 3) + y) * 3) + z

let[@inline always] load_if c a i = if c then Array.unsafe_get a i else 0

(* Keep [20 + n] values live across an optional call. *)
let[@inline always] f n a c =
  let v0 = load4 a 0 in
  let v1 = load4 a 4 in
  let v2 = load4 a 8 in
  let v3 = load4 a 12 in
  let v4 = load4 a 16 in
  let w0 = load_if (n > 0) a 20 in
  let w1 = load_if (n > 1) a 21 in
  let w2 = load_if (n > 2) a 22 in
  let w3 = load_if (n > 3) a 23 in
  let w4 = load_if (n > 4) a 24 in
  let w5 = load_if (n > 5) a 25 in
  let w6 = load_if (n > 6) a 26 in
  let w7 = load_if (n > 7) a 27 in
  if c then nop ();
  let s = add4 (add4 (add4 (add4 (add4 0 v0) v1) v2) v3) v4 in
  add4 (add4 s #(w0, w1, w2, w3)) #(w4, w5, w6, w7)

let[@inline never] f20 a c = f 0 a c
let[@inline never] f21 a c = f 1 a c
let[@inline never] f22 a c = f 2 a c
let[@inline never] f23 a c = f 3 a c
let[@inline never] f24 a c = f 4 a c
let[@inline never] f25 a c = f 5 a c
let[@inline never] f26 a c = f 6 a c
let[@inline never] f27 a c = f 7 a c
let[@inline never] f28 a c = f 8 a c

let[@inline never] rec under_frames n f a =
  if n = 0 then f a true else 1 + under_frames (n - 1) f a

let binding = Dynamic.make ()

let () =
  let a = Array.init 28 (fun i -> i * 7919) in
  let test f =
    let expected = f a true in
    for n = 0 to 40 do
      let in_fiber () =
        let r = under_frames n f a in
        assert (r = n + expected);
        match freeze_scope () with
        | Null -> failwith "the binding of the parent is not visible"
        | This _ -> ()
      in
      Effect.Deep.match_with in_fiber ()
        { retc = Fun.id; exnc = raise; effc = (fun _ -> None) }
    done
  in
  Dynamic.with_temporarily binding () ~f:(fun () ->
    List.iter test [f20; f21; f22; f23; f24; f25; f26; f27; f28];
    { Modes.Many.many = { Modes.Aliased.aliased = { Modes.Global.global = () } } })
  |> ignore
